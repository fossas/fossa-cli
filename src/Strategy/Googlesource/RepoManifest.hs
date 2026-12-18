{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Google's repo tool: projects are described by a manifest XML
-- (@.repo/manifests/manifest.xml@) below the build unit's directory.
-- Discovery walks for that file ('discoverVisitor'); root detection
-- ('HasProjectRoots') peeks for the @.repo@ directory and reports the tree
-- root as one build unit, marked by the manifest XML.
module Strategy.Googlesource.RepoManifest (
  discover,
  buildGraph,
  validateProject,
  validateProjects,
  nestedValidatedProjects,
  ManifestGitConfigError,
  RepoManifest (..),
  RepoManifestProject (..),
  ManifestRemote (..),
  ManifestDefault (..),
  ManifestProject (..),
  ValidatedProject (..),
  discoverVisitor,
  mkProject,
) where

import App.Fossa.Analyze.Types (AnalyzeProject (analyzeProjectStaticOnly), analyzeProject)
import Control.Applicative (optional, (<|>))
import Control.Effect.Diagnostics (
  Diagnostics,
  Has,
  ToDiagnostic (..),
  fatal,
  fatalText,
  tagError,
  warn,
 )
import Control.Effect.Reader (Reader)
import Control.Monad (unless)
import Data.Aeson (ToJSON)
import Data.Either.Combinators (maybeToRight)
import Data.Foldable (find)
import Data.HashMap.Strict qualified as HM
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Set qualified as Set
import Data.String.Conversion (toString, toText)
import Data.Text (Text, isSuffixOf)
import DepTypes (
  DepEnvironment (EnvProduction),
  DepType (GooglesourceType),
  Dependency (..),
  VerConstraint (CEq),
 )
import Discovery.Filters (AllFilters)
import Discovery.Roots (HasProjectRoots (..), ProjectRoot (..))
import Discovery.Simple (simpleDiscover)
import Discovery.Walk (
  WalkStep (WalkContinue, WalkSkipAll),
  fileName,
  walkWithFilters',
 )
import Effect.ReadFS (
  ReadFS,
  doesDirExist,
  doesFileExist,
  listDir',
  readContentsText,
  readContentsXML,
 )
import Errata (Errata (..))
import GHC.Generics (Generic)
import Graphing (Graphing, unfold)
import Parse.XML (FromXML (..), attr, child, children)
import Path (
  Abs,
  Dir,
  File,
  Path,
  dirname,
  mkRelDir,
  mkRelFile,
  parent,
  parseRelFile,
  (</>),
 )
import Text.GitConfig.Parser (Section (..), parseConfig)
import Text.Megaparsec (errorBundlePretty)
import Text.URI (URI, mkURI, relativeTo, render)
import Types (
  DependencyResults (..),
  DiscoveredProject (..),
  DiscoveredProjectType (RepoManifestProjectType),
  GraphBreadth (Partial),
 )

discover :: (Has ReadFS sig m, Has Diagnostics sig m, Has (Reader AllFilters) sig m) => Path Abs Dir -> m [DiscoveredProject RepoManifestProject]
discover = simpleDiscover findProjects mkProject RepoManifestProjectType

-- We're looking for a file called "manifest.xml" in a directory called ".repo"
findProjects :: (Has ReadFS sig m, Has Diagnostics sig m, Has (Reader AllFilters) sig m) => Path Abs Dir -> m [RepoManifestProject]
findProjects = walkWithFilters' discoverVisitor

discoverVisitor :: (Has ReadFS sig m) => Path Abs Dir -> [Path Abs Dir] -> [Path Abs File] -> m ([RepoManifestProject], WalkStep)
discoverVisitor _ _ files = do
  case find (\f -> "manifest.xml" == fileName f) files of
    Nothing -> pure ([], WalkContinue)
    Just file ->
      if dirname (parent file) == $(mkRelDir ".repo")
        then pure ([RepoManifestProject file], WalkSkipAll)
        else pure ([], WalkContinue)

newtype RepoManifestProject = RepoManifestProject
  { repoManifestXml :: Path Abs File
  }
  deriving (Eq, Ord, Show, Generic)

instance ToJSON RepoManifestProject

-- | Root detection: the AOSP build-unit root is the directory that directly
-- holds a @.repo@ directory — the AOSP tree is one build unit. @.repo@ is a
-- directory, so the walk's file listing never shows it: this instance peeks
-- at it with its ReadFS effects and, when it is there, lists
-- @.repo/manifests@ looking for manifest XML directly inside (e.g.
-- @default.xml@):
--
-- * XML present ⇒ the directory is a root marked by the chosen XML —
--   @default.xml@ when present, else the sorted-first XML; the choice never
--   keys off listing order (the walk's listing is raw readdir and
--   nondeterministic). The marker is a real file. The walk skips the subtree
--   below the root: subprojects are discovered dynamically inside it.
-- * no XML ⇒ definite absence: no root.
-- * listing failure ⇒ fail open: a root marked by the @.repo@ directory
--   path — the best available marker. It is a directory wearing 'Path' 'Abs'
--   'File' (never read; display and dedup key only), plus a warning
--   diagnostic.
--
-- The @.repo@ gate uses 'doesDirExist', whose fail-closed semantics (any stat
-- failure reports absence) are established codebase behaviour. The narrow
-- hole — @.repo@ present but its stat fails while its parent lists — reports
-- no root. A future signature change passing the walk's sub-directories into
-- 'projectRoots' would close the hole by construction (the listing already
-- contains @.repo@); deferred, since it churns every instance and spec call
-- site.
instance HasProjectRoots RepoManifestProject where
  projectRoots _ dir _files = do
    hasRepo <- doesDirExist (dir </> $(mkRelDir ".repo"))
    if not hasRepo
      then pure []
      else do
        listing <- listDir' (dir </> $(mkRelDir ".repo") </> $(mkRelDir "manifests"))
        case listing of
          Left err -> do
            warn err
            pure [ProjectRoot dir RepoManifestProjectType (dir </> $(mkRelFile ".repo"))]
          Right (_, files) -> case pickManifestXml files of
            Nothing -> pure []
            Just marker -> pure [ProjectRoot dir RepoManifestProjectType marker]

-- | Deterministic manifest-XML choice: @default.xml@ when present, else the
-- sorted-first XML. Sorting, never listing order: the walk's file listing is
-- raw readdir and proven nondeterministic.
pickManifestXml :: [Path Abs File] -> Maybe (Path Abs File)
pickManifestXml files = find isDefault xmls <|> listToMaybe (sort xmls)
  where
    xmls = filter isXml files
    isXml = isSuffixOf ".xml" . toText . fileName
    isDefault = ("default.xml" ==) . fileName

mkProject :: RepoManifestProject -> DiscoveredProject RepoManifestProject
mkProject project =
  DiscoveredProject
    { projectType = RepoManifestProjectType
    , projectBuildTargets = mempty
    , projectData = project
    , projectPath = parent $ repoManifestXml project
    }

instance AnalyzeProject RepoManifestProject where
  analyzeProject _ = getDeps
  analyzeProjectStaticOnly _ = getDeps

getDeps :: (Has ReadFS sig m, Has Diagnostics sig m) => RepoManifestProject -> m DependencyResults
getDeps = analyze' . repoManifestXml

analyze' :: (Has ReadFS sig m, Has Diagnostics sig m) => Path Abs File -> m DependencyResults
analyze' file = do
  graph <- buildGraph <$> nestedValidatedProjects (parent file) file
  pure $
    DependencyResults
      { dependencyGraph = graph
      , dependencyGraphBreadth = Partial
      , dependencyManifestFiles = [file]
      }

nestedValidatedProjects :: (Has ReadFS sig m, Has Diagnostics sig m) => Path Abs Dir -> Path Abs File -> m [ValidatedProject]
nestedValidatedProjects rootDir file = do
  manifest <- readContentsXML @RepoManifest file
  manifestWithFixedRemotes <- fixRelativeRemotes manifest rootDir
  validatedIncludedProjects <- validatedProjectsFromIncludes manifestWithFixedRemotes (parent file) rootDir
  let validatedDirectProjects = validateProjects manifestWithFixedRemotes
  case validatedDirectProjects of
    Nothing -> fatalText "Error creating validated projects"
    Just ps -> pure $ ps ++ validatedIncludedProjects

fixRelativeRemotes :: (Has ReadFS sig m, Has Diagnostics sig m) => RepoManifest -> Path Abs Dir -> m RepoManifest
fixRelativeRemotes manifest rootDir = do
  let remotes = manifestRemotes manifest
  fixedRemotes <- traverse (fixRemote rootDir) remotes
  pure $ manifest{manifestRemotes = fixedRemotes}

fixRemote :: (Has ReadFS sig m, Has Diagnostics sig m) => Path Abs Dir -> ManifestRemote -> m ManifestRemote
fixRemote rootDir remote = do
  let configFile = rootDir </> $(mkRelFile "manifests.git/config")

  exists <- doesFileExist configFile
  unless exists (fatal $ MissingGitConfig $ toText $ show configFile)

  contents <- readContentsText configFile
  config <- tagError (GitConfigParse . toText . errorBundlePretty) (parseConfig contents)

  let fixedUri :: Either Text URI
      fixedUri = do
        (Section _ properties) <- maybeToRight "No section found" $ find isOrigin config
        remoteUrl <- maybeToRight "url lookup failed in git remote" (HM.lookup "url" properties)
        rUrl <- maybeToRight "mkURI failed on rUrl" $ mkURI remoteUrl
        fUrl <- maybeToRight "mkURI failed on remote fetch URL" $ mkURI $ remoteFetch remote
        maybeToRight
          ("relativeTo failed for URLs remoteUrl = " <> remoteUrl <> " and remoteFetch remote = " <> remoteFetch remote)
          (fUrl `relativeTo` rUrl)

  url <- tagError InvalidRemote fixedUri
  pure $ remote{remoteFetch = render url}
  where
    isOrigin :: Section -> Bool
    isOrigin (Section ["remote", "origin"] _) = True
    isOrigin _ = False

-- If a manifest has an include tag, the included manifest will be found in "manifests/<name attribute>" relative
-- to the original manifest file.
-- A minimal manifest with an include tag will look like this:
-- <manifest>
--   <include name="default.xml" />
-- </manifest>
-- If you see that, you need to look for `manifests/default.xml`, where the manifests directory will
-- be a sibling to the original manifest you were parsing.
validatedProjectsFromIncludes :: (Has ReadFS sig m, Has Diagnostics sig m) => RepoManifest -> Path Abs Dir -> Path Abs Dir -> m [ValidatedProject]
validatedProjectsFromIncludes manifest parentDir rootDir = do
  let manifestIncludeFiles :: [Text]
      manifestIncludeFiles = map includeName $ manifestIncludes manifest
      pathRelativeToManifestDir :: Text -> Maybe (Path Abs File)
      pathRelativeToManifestDir file = (parentDir </>) <$> parseRelFile ("manifests/" ++ toString file)
      manifestFiles :: Maybe [Path Abs File]
      manifestFiles = traverse pathRelativeToManifestDir manifestIncludeFiles
  case manifestFiles of
    Nothing -> fatalText "Error"
    (Just (fs :: [Path Abs File])) -> concat <$> traverse (nestedValidatedProjects rootDir) fs

-- DTD for the Repo manifest.xml file: https://gerrit.googlesource.com/git-repo/+/master/docs/manifest-format.md
-- Note that the DTD is only "roughly adhered to" according to the documentation. For example, the DTD says that
-- there will be zero or more project and remote tags (it uses a `*`), but the documentation specifies at least one
-- for both of these tags (which should be denoted by a `+` in the DTD).
data RepoManifest = RepoManifest
  { manifestDefault :: Maybe ManifestDefault
  , manifestRemotes :: [ManifestRemote]
  , manifestProjects :: [ManifestProject]
  , manifestIncludes :: [ManifestInclude]
  }
  deriving (Eq, Ord, Show)

data ManifestRemote = ManifestRemote
  { remoteName :: Text
  , remoteFetch :: Text
  , remoteRevision :: Maybe Text
  }
  deriving (Eq, Ord, Show)

data ManifestDefault = ManifestDefault
  { defaultRemote :: Maybe Text
  , defaultRevision :: Maybe Text
  }
  deriving (Eq, Ord, Show)

data ManifestProject = ManifestProject
  { projectName :: Text
  , projectPath :: Maybe Text
  , projectRemote :: Maybe Text
  , projectRevision :: Maybe Text
  }
  deriving (Eq, Ord, Show)

newtype ManifestInclude = ManifestInclude {includeName :: Text} deriving (Eq, Ord, Show)

data ValidatedProject = ValidatedProject
  { validatedProjectName :: Text
  , validatedProjectPath :: Text
  , validatedProjectUrl :: URI
  , validatedProjectRevision :: Text
  }
  deriving (Eq, Ord, Show)

-- If a project does not have a path, then use its name for the path
projectPathOrName :: ManifestProject -> Text
projectPathOrName ManifestProject{projectPath = Nothing, projectName = name} = name
projectPathOrName ManifestProject{projectPath = Just path} = path

-- A project's revision comes from the first of these that we encounter:
--   * If the project has a revision attribute, then use that
--   * If the project has a remote attribute and the remote it points to has a revision attribute, use that
--   * If the project does not have a remote attribute and the default remote has a revision attribute, use that
--   * Otherwise, use the revision attribute on the project's default tag
--   That leaves these error cases:
--   * If the project does not have a remote attribute and there is no default remote, then blow up
--   * If the project does not have a revision and there is no default revision from either its remote or the default, then blow up
revisionForProject :: RepoManifest -> ManifestProject -> Maybe Text
revisionForProject manifest project =
  projectRevision project
    <|> (remoteForProject manifest project >>= remoteRevision)
    <|> (manifestDefault manifest >>= defaultRevision)

-- The URL for a project is the project's name appended to the fetch attribute of the project's remote
urlForProject :: RepoManifest -> ManifestProject -> Maybe URI
urlForProject manifest project = do
  remote <- remoteForProject manifest project
  remoteUri <- mkURI $ remoteFetch remote
  projectn <- mkURI $ projectName project
  projectn `relativeTo` remoteUri

remoteForProject :: RepoManifest -> ManifestProject -> Maybe ManifestRemote
remoteForProject manifest project =
  remoteNameString >>= remoteByName manifest
  where
    remoteNameString = projectRemote project <|> (manifestDefault manifest >>= defaultRemote)

remoteByName :: RepoManifest -> Text -> Maybe ManifestRemote
remoteByName manifest remoteNameString =
  find (\r -> remoteName r == remoteNameString) (manifestRemotes manifest)

validateProjects :: RepoManifest -> Maybe [ValidatedProject]
validateProjects manifest =
  traverse (validateProject manifest) (manifestProjects manifest)

validateProject :: RepoManifest -> ManifestProject -> Maybe ValidatedProject
validateProject manifest project = do
  revision <- revisionForProject manifest project
  url <- urlForProject manifest project
  pure $ ValidatedProject (projectName project) (projectPathOrName project) url revision

instance FromXML RepoManifest where
  parseElement el =
    RepoManifest
      <$> optional (child "default" el)
      <*> children "remote" el
      <*> children "project" el
      <*> children "include" el

instance FromXML ManifestDefault where
  parseElement el =
    ManifestDefault
      <$> optional (attr "remote" el)
      <*> optional (attr "revision" el)

instance FromXML ManifestRemote where
  parseElement el =
    ManifestRemote
      <$> attr "name" el
      <*> attr "fetch" el
      <*> optional (attr "revision" el)

instance FromXML ManifestProject where
  parseElement el =
    ManifestProject
      <$> attr "name" el
      <*> optional (attr "path" el)
      <*> optional (attr "remote" el)
      <*> optional (attr "revision" el)

instance FromXML ManifestInclude where
  parseElement el =
    ManifestInclude <$> attr "name" el

buildGraph :: [ValidatedProject] -> Graphing Dependency
buildGraph projects = unfold projects (const []) toDependency
  where
    toDependency ValidatedProject{..} =
      Dependency
        { dependencyType = GooglesourceType
        , dependencyName = validatedProjectName
        , dependencyVersion = Just (CEq validatedProjectRevision)
        , dependencyLocations = [render validatedProjectUrl]
        , dependencyTags = Map.empty
        , dependencyEnvironments = Set.singleton EnvProduction
        }

data ManifestGitConfigError
  = InvalidRemote Text
  | GitConfigParse Text
  | MissingGitConfig Text
  deriving (Eq, Ord, Show)

instance ToDiagnostic ManifestGitConfigError where
  renderDiagnostic = \case
    InvalidRemote remote -> do
      let header = "An invalid remote was encountered when parsing manifest files: " <> remote
      Errata (Just header) [] Nothing
    GitConfigParse err -> do
      let header = "An error occurred when parsing a git config: " <> err
      Errata (Just header) [] Nothing
    MissingGitConfig path -> do
      let header = "A git config was missing: " <> path
      Errata (Just header) [] Nothing
