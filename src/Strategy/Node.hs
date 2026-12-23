{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskell #-}

module Strategy.Node (
  discover,
  discoverVisitor,
  finalizeProjects,
  pkgGraph,
  NodeProject (..),
  getDeps,
  findWorkspaceBuildTargets,
  extractDepListsForTargets,
  resolveNpmV3WorkspacePaths,
  resolvePnpmImporterKeys,
) where

import Algebra.Graph.AdjacencyMap qualified as AM
import Algebra.Graph.AdjacencyMap.Extra qualified as AME
import App.Fossa.Analyze.LicenseAnalyze (LicenseAnalyzeProject, licenseAnalyzeProject)
import App.Fossa.Analyze.Types (AnalyzeProject (analyzeProject, analyzeProjectStaticOnly))
import Control.Carrier.Diagnostics (errDoc)
import Control.Effect.Diagnostics (
  Diagnostics,
  Has,
  context,
  errCtx,
  errHelp,
  fatalText,
  fromEitherShow,
  fromMaybe,
  recover,
  warnOnErr,
 )
import Control.Effect.Reader (Reader)
import Control.Monad (filterM, void, when, (<=<))
import Data.Glob (Glob)
import Data.Glob qualified as Glob
import Data.List.Extra (singleton)
import Data.Map (Map, toList)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, isJust, isNothing, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Set.NonEmpty qualified as NonEmptySet
import Data.String.Conversion (decodeUtf8, toString, toText)
import Data.Tagged (applyTag)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Yaml.Aeson (ToJSON)
import Diag.Common (
  MissingDeepDeps (MissingDeepDeps),
  MissingEdges (MissingEdges),
 )
import Discovery.Filters (AllFilters, nodeToolFamily, withMultiToolFilter)
import Discovery.Walk (
  WalkStep (WalkSkipSome),
  findFileNamed,
  walkWithFilters',
 )
import Effect.Logger (
  Logger,
  logWarn,
  pretty,
 )
import Effect.ReadFS (
  ReadFS,
  doesFileExist,
  readContentsBSLimit,
  readContentsJson,
  readContentsYaml,
 )
import GHC.Generics (Generic)
import Path (
  Abs,
  Dir,
  File,
  Path,
  Rel,
  mkRelFile,
  parent,
  stripProperPrefix,
  toFilePath,
  (</>),
 )
import Strategy.Node.Bun.BunLock qualified as BunLock
import Strategy.Node.Bun.Workspaces (bunWorkspaceMatches, readBunWorkspaces, workspacesEntry)
import Strategy.Node.Errors (CyclicPackageJson (CyclicPackageJson), MissingNodeLockFile (..), fossaNodeDocUrl, npmLockFileDocUrl, yarnLockfileDocUrl, yarnV2LockfileDocUrl)
import Strategy.Node.Npm.PackageLock qualified as PackageLock
import Strategy.Node.Npm.PackageLockV3 qualified as PackageLockV3
import Strategy.Node.PackageJson (
  Development,
  FlatDeps (FlatDeps),
  Manifest (..),
  NodePackage (NodePackage),
  PackageJson (..),
  PkgJsonGraph (..),
  PkgJsonLicense (LicenseObj, LicenseText),
  PkgJsonLicenseObj (licenseUrl),
  PkgJsonWorkspaces (PkgJsonWorkspaces, unWorkspaces),
  Production,
  WorkspacePackageNames (WorkspacePackageNames),
  pkgFileList,
 )
import Strategy.Node.PackageJson qualified as PackageJson
import Strategy.Node.Pnpm.PnpmLock qualified as PnpmLock
import Strategy.Node.Pnpm.Workspace (PnpmWorkspace (workspaceSpecs), resolveCatalogReferences)
import Strategy.Node.YarnV1.YarnLock qualified as V1
import Strategy.Node.YarnV2.YarnLock qualified as V2
import System.FilePath qualified as FP
import Types (
  BuildTarget (BuildTarget),
  DependencyResults (DependencyResults),
  DiscoveredProject (..),
  DiscoveredProjectType (BunProjectType, NpmProjectType, PnpmProjectType, YarnProjectType),
  FoundTargets (FoundTargets, ProjectWithoutTargets),
  GraphBreadth (Complete, Partial),
  License (License),
  LicenseResult (LicenseResult, licensesFound),
  LicenseType (LicenseURL, UnknownType),
  licenseFile,
  unBuildTarget,
 )

skipJsFolders :: WalkStep
skipJsFolders = WalkSkipSome ["node_modules", "bower_components", ".yarn"]

discover ::
  ( Has Diagnostics sig m
  , Has Logger sig m
  , Has ReadFS sig m
  , Has (Reader AllFilters) sig m
  ) =>
  Path Abs Dir ->
  m [DiscoveredProject NodeProject]
discover dir = withMultiToolFilter nodeToolFamily $ finishProjects (collectManifests dir)

collectManifests :: (Has ReadFS sig m, Has Diagnostics sig m, Has (Reader AllFilters) sig m) => Path Abs Dir -> m [Manifest]
collectManifests = walkWithFilters' discoverVisitor

-- | Per-directory collector for the shared discovery walk: gather package.json
-- paths, skipping JS dependency subtrees — the same candidate set
-- 'collectManifests' collects.
discoverVisitor :: (Has ReadFS sig m) => Path Abs Dir -> [Path Abs Dir] -> [Path Abs File] -> m ([Manifest], WalkStep)
discoverVisitor _ _ files =
  case findFileNamed "package.json" files of
    Nothing -> pure ([], skipJsFolders)
    Just jsonFile -> pure ([Manifest jsonFile], skipJsFolders)

-- | Batch phase for the shared discovery walk: read the manifests the visitor
-- collected and turn them into projects (the same graph build/split that
-- 'discover' runs).  'withMultiToolFilter' still gates the whole strategy: the
-- shared walk's own consumer gate keys on a single project type, so the
-- finalizer re-applies the any-of-all-Node-tools gate to guarantee no projects
-- are produced when it is off.
finalizeProjects ::
  ( Has Diagnostics sig m
  , Has Logger sig m
  , Has ReadFS sig m
  , Has (Reader AllFilters) sig m
  ) =>
  Path Abs Dir ->
  -- | manifests collected by 'discoverVisitor'
  m [Manifest] ->
  m [DiscoveredProject NodeProject]
finalizeProjects _ collect = withMultiToolFilter nodeToolFamily $ finishProjects collect

-- | The post-collection pipeline both collection paths share: read the
-- collected manifests, build the workspace graph, split it into chunks, and
-- convert each chunk to a project.  Extracted so that a change to one
-- collection path cannot change the results of the other.
finishProjects ::
  ( Has Diagnostics sig m
  , Has Logger sig m
  , Has ReadFS sig m
  ) =>
  m [Manifest] ->
  m [DiscoveredProject NodeProject]
finishProjects collect =
  context "NodeJS" $ do
    manifestList <- context "Finding nodejs/pnpm projects" collect
    manifestMap <- context "Reading manifest files" $ (Map.fromList . catMaybes) <$> traverse loadPackage manifestList
    if Map.null manifestMap
      then -- If the map is empty, we found no JS projects, we return early.
        pure []
      else do
        bunRoots <- Set.fromList <$> filterM usesBunLockfile (Map.keys $ Map.filter (not . null . unWorkspaces . packageWorkspaces) manifestMap)
        globalGraph <- context "Building global workspace graph" $ pure $ buildManifestGraph bunRoots manifestMap
        -- TODO: refactor splitGraph to report which cycle we hit, not just report some unknown cycle
        graphs <- context "Splitting global graph into chunks" $ fromMaybe CyclicPackageJson $ splitGraph globalGraph
        context "Converting graphs to analysis targets" $ traverse (mkProject <=< identifyProjectType) graphs

mkProject ::
  (Has Diagnostics sig m, Has Logger sig m) =>
  NodeProject ->
  m (DiscoveredProject NodeProject)
mkProject project = do
  let (graph, typename) = case project of
        Yarn _ g -> (g, YarnProjectType)
        NPMLock _ g -> (g, NpmProjectType)
        NPM g -> (g, NpmProjectType)
        Bun _ g -> (g, BunProjectType)
        Pnpm _ g -> (g, PnpmProjectType)
      -- Only expose build targets for project types whose getDeps actually
      -- honors them. Otherwise users see per-package targets in list-targets
      -- but filtering has no effect on analysis.
      honorsTargets = case project of
        Yarn _ _ -> True
        NPMLock _ _ -> True
        Pnpm _ _ -> True
        _ -> False
      projectBuildTargets' = if honorsTargets then findWorkspaceBuildTargets graph else ProjectWithoutTargets
  Manifest rootManifest <- fromEitherShow $ findWorkspaceRootManifest graph
  -- Discovery diagnostics are only rendered under --debug, so log the
  -- reason that workspace targets are unavailable as a normal warning.
  let unnamed = unnamedWorkspaceManifests graph
  when (honorsTargets && not (null unnamed)) $
    logWarn . pretty $
      "Workspace package.json files missing a `name`: "
        <> Text.intercalate ", " (map (toText . toFilePath . unManifest) unnamed)
        <> ". No build targets are offered and the whole workspace is analyzed as one unit."
        <> " Add a `name` to each file to select members individually with --only-target or targets.only in .fossa.yml."
  pure $
    DiscoveredProject
      { projectType = typename
      , projectPath = parent rootManifest
      , projectBuildTargets = projectBuildTargets'
      , projectData = project
      }

-- | Build targets from workspace package names (root + members).
-- If the workspace graph has children (i.e., workspace members), each
-- package name becomes a 'BuildTarget', along with the root's own name.
-- If there are no workspace children (single-package project), or any package
-- declares no @name@, returns 'ProjectWithoutTargets'.
findWorkspaceBuildTargets :: PkgJsonGraph -> FoundTargets
findWorkspaceBuildTargets graph =
  let WorkspacePackageNames childNames = findWorkspaceNames graph
   in if Set.null childNames || not (null (unnamedWorkspaceManifests graph))
        then ProjectWithoutTargets
        else case workspaceRootName graph of
          -- Everything that resolves selected targets back to manifests
          -- matches on the package name, so a nameless package could never be
          -- selected and its dependencies would be dropped by any selection,
          -- including the default of every target. Offer no targets instead;
          -- 'mkProject' warns so the user knows why.
          Nothing -> ProjectWithoutTargets
          Just n ->
            let allNames = Set.insert n childNames
             in maybe ProjectWithoutTargets FoundTargets (NonEmptySet.nonEmpty (Set.map BuildTarget allNames))

-- | The @name@ of the workspace root's package.json, if it declares one.
workspaceRootName :: PkgJsonGraph -> Maybe Text
workspaceRootName graph@PkgJsonGraph{jsonLookup} = do
  root <- either (const Nothing) Just $ findWorkspaceRootManifest graph
  packageName =<< Map.lookup root jsonLookup

-- | Unnamed packages in a workspace cannot be selected, even by the default
-- selection of all targets. Keep analysis unscoped to retain their dependencies.
-- A single-package project already has no targets and needs no warning.
unnamedWorkspaceManifests :: PkgJsonGraph -> [Manifest]
unnamedWorkspaceManifests PkgJsonGraph{jsonGraph, jsonLookup}
  | null (AM.edgeList jsonGraph) = []
  | otherwise = Map.keys $ Map.filter (isNothing . packageName) jsonLookup

instance AnalyzeProject NodeProject where
  analyzeProject = getDeps
  analyzeProjectStaticOnly = getDeps

getDeps ::
  ( Has ReadFS sig m
  , Has Diagnostics sig m
  , Has Logger sig m
  ) =>
  FoundTargets ->
  NodeProject ->
  m DependencyResults
getDeps targets (Yarn yarnLockFile graph) = analyzeYarn targets yarnLockFile graph
getDeps targets (NPMLock packageLockFile graph) = analyzeNpmLock targets packageLockFile graph
getDeps targets (Pnpm pnpmLockFile graph) = analyzePnpmLock targets pnpmLockFile graph
getDeps _ (Bun bunLockFile _) = analyzeBunLock bunLockFile
getDeps _ (NPM graph) = analyzeNpm graph

analyzePnpmLock :: (Has Diagnostics sig m, Has ReadFS sig m, Has Logger sig m) => FoundTargets -> Manifest -> PkgJsonGraph -> m DependencyResults
analyzePnpmLock targets (Manifest pnpmLockFile) graph = do
  result <- PnpmLock.analyze (resolvePnpmImporterKeys targets graph) pnpmLockFile
  pure $ DependencyResults result Complete [pnpmLockFile]

analyzeBunLock :: (Has Diagnostics sig m, Has ReadFS sig m) => Manifest -> m DependencyResults
analyzeBunLock (Manifest bunLockFile) = do
  result <- BunLock.analyze bunLockFile
  pure $ DependencyResults result Complete [bunLockFile]

analyzeNpmLock :: (Has Diagnostics sig m, Has ReadFS sig m, Has Logger sig m) => FoundTargets -> Manifest -> PkgJsonGraph -> m DependencyResults
analyzeNpmLock targets (Manifest npmLockFile) graph = do
  npmLockVersion <- detectNpmLockVersion npmLockFile
  result <- case npmLockVersion of
    NpmLockV3Compatible -> PackageLockV3.analyze (resolveNpmV3WorkspacePaths targets graph) npmLockFile
    NpmLockV1Compatible -> PackageLock.analyze npmLockFile (extractDepListsForTargets targets graph) (findWorkspaceNames graph)
  pure $ DependencyResults result Complete [npmLockFile]

analyzeNpm :: (Has Diagnostics sig m, Has Logger sig m, Has ReadFS sig m) => PkgJsonGraph -> m DependencyResults
analyzeNpm wsGraph = do
  void
    . recover
    . warnOnErr MissingEdges
    . warnOnErr MissingDeepDeps
    . errCtx MissingNodeLockFileCtx
    . errHelp MissingNodeLockFileHelp
    . errDoc fossaNodeDocUrl
    . errDoc npmLockFileDocUrl
    . errDoc yarnLockfileDocUrl
    . errDoc yarnV2LockfileDocUrl
    $ fatalText "Lock files - yarn.lock or package-lock.json were not discovered."

  resolved <- traverse (\(Manifest file, pkg) -> resolveCatalogReferences file pkg) (Map.toList $ jsonLookup wsGraph)
  graph <- PackageJson.analyze $ map fst resolved
  let catalogFiles = Set.toList . Set.fromList $ mapMaybe snd resolved
  pure $ DependencyResults graph Partial $ pkgFileList wsGraph <> catalogFiles

analyzeYarn ::
  ( Has Diagnostics sig m
  , Has ReadFS sig m
  ) =>
  FoundTargets ->
  Manifest ->
  PkgJsonGraph ->
  m DependencyResults
analyzeYarn targets (Manifest yarnLockFile) pkgJsonGraph = do
  yarnVersion <- detectYarnVersion yarnLockFile
  let analyzeFunc = case yarnVersion of
        V1 -> V1.analyze
        V2Compatible -> V2.analyze

  graph <- analyzeFunc yarnLockFile $ extractDepListsForTargets targets pkgJsonGraph
  pure . DependencyResults graph Complete $ yarnLockFile : pkgFileList pkgJsonGraph

detectYarnVersion ::
  ( Has Diagnostics sig m
  , Has ReadFS sig m
  ) =>
  Path Abs File ->
  m YarnVersion
detectYarnVersion yarnfile = do
  -- we expect the v1 header to end at char 82
  contents <- decodeUtf8 <$> readContentsBSLimit yarnfile 100
  if "yarn lockfile v1" `Text.isInfixOf` contents
    then pure V1
    else pure V2Compatible

data YarnVersion
  = V1
  | V2Compatible

data NpmLockVersion
  = NpmLockV1Compatible
  | NpmLockV3Compatible

detectNpmLockVersion ::
  ( Has Diagnostics sig m
  , Has ReadFS sig m
  ) =>
  Path Abs File ->
  m NpmLockVersion
detectNpmLockVersion npmLockFile = do
  isV3Compatible <- recover $ readContentsJson @PackageLockV3.PackageLockV3 npmLockFile
  if isJust isV3Compatible
    then pure NpmLockV3Compatible
    else pure NpmLockV1Compatible

-- | Find every manifest that is a child of some other package and look
-- up their @packageName@ in the @jsonLookup@ map.
findWorkspaceNames :: PkgJsonGraph -> WorkspacePackageNames
findWorkspaceNames PkgJsonGraph{..} =
  WorkspacePackageNames
    . Set.fromList
    $ workspaceNames
  where
    childManifests :: [Manifest]
    childManifests = map snd . AM.edgeList $ jsonGraph

    workspaceNames :: [Text]
    workspaceNames = mapMaybe (packageName <=< flip Map.lookup jsonLookup) childManifests

-- | Map selected build targets (workspace package names) to the root-relative
-- path keys npm v3 lockfiles use: @""@ for the root, @"packages/a"@ for a
-- member. 'Nothing' means no target filter, so no scoping is applied.
resolveNpmV3WorkspacePaths :: FoundTargets -> PkgJsonGraph -> Maybe (Set Text)
resolveNpmV3WorkspacePaths = resolveWorkspacePathKeys ""

-- | Map selected build targets (workspace package names) to the importer keys
-- @pnpm-lock.yaml@ uses: @"."@ for the root, @"packages/a"@ for a member.
-- 'Nothing' means no target filter, so no scoping is applied.
--
-- Identical to 'resolveNpmV3WorkspacePaths' apart from how the two lockfile
-- formats spell the workspace root.
resolvePnpmImporterKeys :: FoundTargets -> PkgJsonGraph -> Maybe (Set Text)
resolvePnpmImporterKeys = resolveWorkspacePathKeys "."

-- | Shared implementation of 'resolveNpmV3WorkspacePaths' and
-- 'resolvePnpmImporterKeys', parameterized by the key the lockfile format uses
-- for the workspace root.
resolveWorkspacePathKeys :: Text -> FoundTargets -> PkgJsonGraph -> Maybe (Set Text)
resolveWorkspacePathKeys _ ProjectWithoutTargets _ = Nothing
resolveWorkspacePathKeys rootKey (FoundTargets targets) graph@PkgJsonGraph{..} =
  case findWorkspaceRootManifest graph of
    Left _ -> Nothing
    Right rootManifest ->
      Just . Set.fromList . map snd $ filter ((`Set.member` targetNames) . fst) namePathPairs
      where
        rootDir = parent $ unManifest rootManifest
        targetNames = Set.map unBuildTarget (NonEmptySet.toSet targets)

        namePathPairs :: [(Text, Text)]
        namePathPairs =
          mapMaybe
            (\(manifest, pj) -> (,) <$> packageName pj <*> manifestToWorkspacePath (unManifest manifest))
            (Map.toList jsonLookup)

        manifestToWorkspacePath :: Path Abs File -> Maybe Text
        manifestToWorkspacePath m =
          let manifestDir = parent m
           in if manifestDir == rootDir
                then Just rootKey
                else -- npm and pnpm both key workspaces with forward slashes on
                -- every OS, so normalize the platform separator before matching.
                  fmap (Text.replace "\\" "/" . toText . FP.dropTrailingPathSeparator . toFilePath) (stripProperPrefix rootDir manifestDir)

extractDepLists :: PkgJsonGraph -> FlatDeps
extractDepLists PkgJsonGraph{..} = foldMap extractSingle $ Map.elems jsonLookup
  where
    mapToSet :: Map Text Text -> Set NodePackage
    mapToSet = Set.fromList . map (uncurry NodePackage) . Map.toList

    extractSingle :: PackageJson -> FlatDeps
    extractSingle PackageJson{..} =
      FlatDeps
        (applyTag @Production $ mapToSet (packageDeps `Map.union` packagePeerDeps))
        (applyTag @Development $ mapToSet packageDevDeps)
        (Map.keysSet jsonLookup)

-- | Like 'extractDepLists', but scoped to the selected workspace targets.
-- When 'ProjectWithoutTargets', includes all deps.
-- When 'FoundTargets', only includes deps from packages whose
-- package name matches a selected target (root or workspace member).
extractDepListsForTargets :: FoundTargets -> PkgJsonGraph -> FlatDeps
extractDepListsForTargets ProjectWithoutTargets graph = extractDepLists graph
extractDepListsForTargets (FoundTargets targets) PkgJsonGraph{..} =
  foldMap extractSingle selectedPackageJsons
  where
    targetNames :: Set Text
    targetNames = Set.map unBuildTarget (NonEmptySet.toSet targets)

    selectedPackageJsons :: [PackageJson]
    selectedPackageJsons =
      filter (maybe False (`Set.member` targetNames) . packageName) $
        Map.elems jsonLookup

    mapToSet :: Map Text Text -> Set NodePackage
    mapToSet = Set.fromList . map (uncurry NodePackage) . Map.toList

    extractSingle :: PackageJson -> FlatDeps
    extractSingle PackageJson{..} =
      FlatDeps
        (applyTag @Production $ mapToSet (packageDeps `Map.union` packagePeerDeps))
        (applyTag @Development $ mapToSet packageDevDeps)
        (Map.keysSet jsonLookup)

loadPackage :: (Has Logger sig m, Has ReadFS sig m, Has Diagnostics sig m) => Manifest -> m (Maybe (Manifest, PackageJson))
loadPackage (Manifest file) = do
  result <- recover $ readContentsJson @PackageJson file
  -- PNPM projects using v9 of the lockfile have their own way to specify workspaces/child projects.
  -- Since there is still a package.json, inject the pnpm-workspace.yaml projects into the ones for that manifest.
  let possiblePnpmWorkspaceFile = Path.parent file </> $(mkRelFile "pnpm-workspace.yaml")
  pnpmResult <- recover $ readContentsYaml @PnpmWorkspace possiblePnpmWorkspaceFile
  pure $ do
    contents@PackageJson{packageWorkspaces} <- result
    let pnpmGlobs = maybe [] workspaceSpecs pnpmResult
    Just (Manifest file, contents{packageWorkspaces = PkgJsonWorkspaces pnpmGlobs <> packageWorkspaces})

-- | Whether the project type of a package.json is Bun's, as
-- 'identifyProjectType' decides it.
usesBunLockfile :: (Has ReadFS sig m) => Manifest -> m Bool
usesBunLockfile (Manifest file) = (== Just BunLockfile) . fmap fst <$> findLockfile file

-- | The roots in the set read their workspaces as Bun does.
buildManifestGraph :: Set Manifest -> Map Manifest PackageJson -> PkgJsonGraph
buildManifestGraph bunRoots manifestMap = PkgJsonGraph adjmap manifestMap
  where
    -- Run 'go' on each key/value pair: (file path, parsed contents of that file)
    adjmap :: AM.AdjacencyMap Manifest
    adjmap =
      manifestVertices
        `AM.overlay` Map.foldrWithKey
          (\k v m -> AM.overlay m $ go k v)
          AM.empty
          manifestMap

    -- Make sure all manifests end up in the graph, ignoring workspaces
    manifestVertices :: AM.AdjacencyMap Manifest
    manifestVertices = AM.vertices $ Map.keys manifestMap

    -- For a single package.json, find all direct children (in terms of workspaces).
    -- Bun 1.5.0 changed how it reads an entry with a backslash, as
    -- @WorkspaceMap::process_names_array@ shows. A Bun root's entry with a
    -- backslash also folds what its spelling with @/@ matches, and what Bun
    -- reads it to list ('bunWorkspaceChildren').
    go :: Manifest -> PackageJson -> AM.AdjacencyMap Manifest
    go path pkgJson =
      let globs = unWorkspaces $ packageWorkspaces pkgJson
          isBunRoot = Set.member path bunRoots
          slashSpellings = if isBunRoot then mapMaybe slashSpelling globs else []
          bunChildren = if isBunRoot then bunWorkspaceChildren path globs else AM.empty
       in foldr (\g m -> AM.overlay m $ findWorkspaceChildren path g) bunChildren (globs <> slashSpellings)

    -- @workspaces_entry@ reads @packages\\*@ as @packages/*@.
    slashSpelling :: Glob Rel -> Maybe (Glob Rel)
    slashSpelling glob =
      let written = toText glob
          converted = workspacesEntry written
       in if converted == written then Nothing else Just (Glob.unsafeGlobRel (toString converted))

    bunWorkspaceChildren :: Manifest -> [Glob Rel] -> AM.AdjacencyMap Manifest
    bunWorkspaceChildren path@(Manifest root) globs =
      let workspaces = readBunWorkspaces (directoryComponents (parent root)) (map toText globs)
       in manifestEdges path . filter (bunWorkspaceMatches workspaces . directoryComponents . parent . unManifest) $ Map.keys manifestMap

    -- The directory's components below the filesystem root.
    directoryComponents :: Path Abs Dir -> [Text]
    directoryComponents = map toText . drop 1 . FP.splitDirectories . toFilePath

    -- Given a workspace pattern, find all matches in the list of known manifest files.
    -- When found, create edges between the root path and the matching children.
    -- A manifest is never its own workspace child, so exclude it from its matches;
    -- otherwise a whole-root glob (e.g. ".") would create a self-edge and look cyclic.
    findWorkspaceChildren :: Manifest -> Glob Rel -> AM.AdjacencyMap Manifest
    findWorkspaceChildren path glob =
      manifestEdges path . filter (/= path) . filter (filterfunc path glob) $
        Map.keys manifestMap

    -- True if qualified glob pattern matches the given file.
    filterfunc :: Manifest -> Glob Rel -> Manifest -> Bool
    filterfunc root glob (Manifest candidate) = candidate `globMatches` qualifyGlobPattern root glob

    -- PNPM workspaces can negate their globs with '!'.
    globMatches :: Path Abs File -> Glob Abs -> Bool
    globMatches p g = case toString g of
      -- labeled unsafe, but we already had a glob before putting it back together again
      ('!' : rest) -> not $ p `Glob.matches` (Glob.unsafeGlobAbs rest)
      _ -> p `Glob.matches` g

    -- Yarn appends the filename to the glob, so we match that behavior
    -- https://github.com/yarnpkg/yarn/blob/master/src/config.js#L821
    -- Normalize so a leading "./" in a workspace glob collapses before matching;
    -- System.FilePattern treats "." as a literal segment and would match nothing.
    qualifyGlobPattern :: Manifest -> Glob Rel -> Glob Abs
    qualifyGlobPattern (Manifest root) = Glob.normalize . Glob.append "package.json" . Glob.prefixWith (parent root)

    -- Create edges from a parent to its children
    manifestEdges :: Ord a => a -> [a] -> AM.AdjacencyMap a
    manifestEdges path children = AM.edges $ map (path,) children

splitGraph :: PkgJsonGraph -> Maybe [PkgJsonGraph]
splitGraph PkgJsonGraph{..} = map (splitFromParent) <$> AME.splitGraph jsonGraph
  where
    splitFromParent :: AM.AdjacencyMap Manifest -> PkgJsonGraph
    splitFromParent graph = PkgJsonGraph graph $ extractMapChunk graph jsonLookup

    extractMapChunk :: Ord k => AM.AdjacencyMap k -> Map k a -> Map k a
    extractMapChunk graph bigmap = Map.fromList . mapMaybe (getpair bigmap) $ AM.vertexList graph

    getpair :: Ord k => Map k a -> k -> Maybe (k, a)
    getpair mapping k = do
      val <- mapping Map.!? k
      pure (k, val)

identifyProjectType ::
  ( Has Logger sig m
  , Has ReadFS sig m
  , Has Diagnostics sig m
  ) =>
  PkgJsonGraph ->
  m NodeProject
identifyProjectType graph = do
  Manifest manifest <- fromEitherShow $ findWorkspaceRootManifest graph
  lockfile <- findLockfile manifest
  pure $ case lockfile of
    Just (YarnLockfile, path) -> Yarn (Manifest path) graph
    Just (NpmLockfile, path) -> NPMLock (Manifest path) graph
    Just (PnpmLockfile, path) -> Pnpm (Manifest path) graph
    Just (BunLockfile, path) -> Bun (Manifest path) graph
    Nothing -> NPM graph

data NodeLockfile
  = YarnLockfile
  | NpmLockfile
  | PnpmLockfile
  | BunLockfile
  deriving (Eq)

-- | The lockfile beside a package.json that decides its project type, in
-- order of precedence.
findLockfile :: (Has ReadFS sig m) => Path Abs File -> m (Maybe (NodeLockfile, Path Abs File))
findLockfile manifest = go candidates
  where
    dir = parent manifest
    candidates =
      [ (YarnLockfile, dir Path.</> $(mkRelFile "yarn.lock"))
      , (NpmLockfile, dir Path.</> $(mkRelFile "package-lock.json"))
      , (PnpmLockfile, dir Path.</> $(mkRelFile "pnpm-lock.yaml"))
      , (BunLockfile, dir Path.</> $(mkRelFile "bun.lock"))
      ]
    go remaining = case remaining of
      [] -> pure Nothing
      candidate@(_, path) : rest -> do
        exists <- doesFileExist path
        if exists then pure (Just candidate) else go rest

data NodeProject
  = Yarn Manifest PkgJsonGraph
  | NPMLock Manifest PkgJsonGraph
  | NPM PkgJsonGraph
  | Bun Manifest PkgJsonGraph
  | Pnpm Manifest PkgJsonGraph
  deriving (Eq, Ord, Show, Generic)

instance LicenseAnalyzeProject NodeProject where
  licenseAnalyzeProject = pure . analyzeLicenses . pkgGraph

analyzeLicenses :: PkgJsonGraph -> [LicenseResult]
analyzeLicenses (PkgJsonGraph _ graph) = mapMaybe (uncurry mkLicenseResult) . toList $ graph

mkLicenseResult :: Manifest -> PackageJson -> Maybe LicenseResult
mkLicenseResult manifest PackageJson{..} = constrLicenseResult <$> allLicenses
  where
    manifestPath = toFilePath . unManifest $ manifest
    allLicenses =
      (singleton <$> packageLicense)
        <> (map LicenseObj <$> packageLicenses)

    mkLicense (LicenseText txt) = License UnknownType txt
    mkLicense (LicenseObj pjlo) = License LicenseURL (licenseUrl pjlo)

    constrLicenseResult licenses =
      LicenseResult
        { licenseFile = manifestPath
        , licensesFound = map mkLicense licenses
        }

instance ToJSON NodeProject

pkgGraph :: NodeProject -> PkgJsonGraph
pkgGraph (Yarn _ pjg) = pjg
pkgGraph (NPMLock _ pjg) = pjg
pkgGraph (NPM pjg) = pjg
pkgGraph (Bun _ pjg) = pjg
pkgGraph (Pnpm _ pjg) = pjg

findWorkspaceRootManifest :: PkgJsonGraph -> Either String Manifest
findWorkspaceRootManifest PkgJsonGraph{jsonGraph} =
  case AM.vertexList $ AM.induce (hasNoIncomingEdges jsonGraph) jsonGraph of
    [x] -> Right x
    _ -> Left "package.json workspace graph must have exactly 1 root manifest"

hasNoIncomingEdges :: Ord a => AM.AdjacencyMap a -> a -> Bool
hasNoIncomingEdges graph item = Set.null $ AM.preSet item graph
