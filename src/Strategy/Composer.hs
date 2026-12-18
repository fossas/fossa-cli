module Strategy.Composer (
  discover,
  buildGraph,
  isPlatformPackage,
  ComposerLock (..),
  CompDep (..),
  ComposerProject (..),
  discoverVisitor,
  mkProject,
) where

import App.Fossa.Analyze.LicenseAnalyze (LicenseAnalyzeProject (licenseAnalyzeProject))
import App.Fossa.Analyze.Types (AnalyzeProject (analyzeProjectStaticOnly), analyzeProject)
import Control.Effect.Diagnostics (
  Diagnostics,
  Has,
  context,
  run,
 )
import Control.Effect.Reader (Reader)
import Control.Monad (unless)
import Data.Aeson.Types (
  FromJSON (parseJSON),
  ToJSON,
  Value (Array, String),
  withObject,
  (.!=),
  (.:),
  (.:?),
 )
import Data.Foldable (traverse_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import DepTypes (
  DepEnvironment (EnvDevelopment, EnvProduction),
  DepType (ComposerType),
  Dependency (..),
  VerConstraint (CEq),
  insertEnvironment,
 )
import Discovery.Filters (AllFilters)
import Discovery.Simple (simpleDiscover)
import Discovery.Walk (
  WalkStep (WalkContinue),
  findFileNamed,
  walkWithFilters',
 )
import Effect.Grapher (
  LabeledGrapher,
  direct,
  edge,
  label,
  withLabeling,
 )
import Effect.ReadFS (ReadFS, readContentsJson)
import GHC.Generics (Generic)
import Graphing (Graphing)
import Path (Abs, Dir, File, Path, toFilePath)
import Types (
  DependencyResults (..),
  DiscoveredProject (..),
  DiscoveredProjectType (..),
  GraphBreadth (Complete),
  License (License),
  LicenseResult (LicenseResult),
  LicenseType (LicenseSPDX),
 )

discover :: (Has ReadFS sig m, Has Diagnostics sig m, Has (Reader AllFilters) sig m) => Path Abs Dir -> m [DiscoveredProject ComposerProject]
discover = simpleDiscover findProjects mkProject ComposerProjectType

findProjects :: (Has ReadFS sig m, Has Diagnostics sig m, Has (Reader AllFilters) sig m) => Path Abs Dir -> m [ComposerProject]
findProjects = walkWithFilters' discoverVisitor

discoverVisitor :: (Has ReadFS sig m) => Path Abs Dir -> [Path Abs Dir] -> [Path Abs File] -> m ([ComposerProject], WalkStep)
discoverVisitor dir _ files = do
  case findFileNamed "composer.lock" files of
    Nothing -> pure ([], WalkContinue)
    Just lock -> do
      let project =
            ComposerProject
              { composerDir = dir
              , composerLock = lock
              , composerJson = findFileNamed "composer.json" files
              }

      pure ([project], WalkContinue)

mkProject :: ComposerProject -> DiscoveredProject ComposerProject
mkProject project =
  DiscoveredProject
    { projectType = ComposerProjectType
    , projectBuildTargets = mempty
    , projectPath = composerDir project
    , projectData = project
    }

getDeps :: (Has ReadFS sig m, Has Diagnostics sig m) => ComposerProject -> m DependencyResults
getDeps project = context "Composer" $ do
  lock <- readContentsJson @ComposerLock (composerLock project)
  graph <- context "Building dependency graph" $ pure (buildGraph lock)
  pure $
    DependencyResults
      { dependencyGraph = graph
      , dependencyGraphBreadth = Complete
      , dependencyManifestFiles = [composerLock project]
      }

data ComposerProject = ComposerProject
  { composerDir :: Path Abs Dir
  , composerLock :: Path Abs File
  , composerJson :: Maybe (Path Abs File)
  }
  deriving (Eq, Ord, Show, Generic)

instance ToJSON ComposerProject

instance AnalyzeProject ComposerProject where
  analyzeProject _ = getDeps
  analyzeProjectStaticOnly _ = getDeps

instance LicenseAnalyzeProject ComposerProject where
  licenseAnalyzeProject = analyzeLicenses . composerJson

analyzeLicenses :: (Has ReadFS sig m, Has Diagnostics sig m) => Maybe (Path Abs File) -> m [LicenseResult]
analyzeLicenses Nothing = pure []
analyzeLicenses (Just licenseFileName) = do
  let mkLicenseResults l = [LicenseResult (toFilePath licenseFileName) l]
      textToLicense = License LicenseSPDX
  contents <- readContentsJson licenseFileName
  pure . mkLicenseResults . map textToLicense . filter (not . Text.null) . unLicense . license $ contents

data ComposerLock = ComposerLock
  { lockPackages :: [CompDep]
  , lockPackagesDev :: [CompDep]
  }
  deriving (Eq, Ord, Show)

data CompDep = CompDep
  { depName :: Text
  , depVersion :: Text
  , depRequire :: Maybe (Map Text Text)
  -- ^ name to version spec
  , depRequireDev :: Maybe (Map Text Text)
  , depProvide :: Maybe (Map Text Text)
  , depReplace :: Maybe (Map Text Text)
  }
  deriving (Eq, Ord, Show)

instance FromJSON ComposerLock where
  parseJSON = withObject "ComposerLock" $ \obj ->
    ComposerLock
      <$> obj .: "packages"
      <*> obj .: "packages-dev"

instance FromJSON CompDep where
  parseJSON = withObject "CompDep" $ \obj ->
    CompDep
      <$> obj .: "name"
      <*> obj .: "version"
      <*> obj .:? "require"
      <*> obj .:? "require-dev"
      <*> obj .:? "provide"
      <*> obj .:? "replace"

newtype ComposerLicenses = ComposerLicenses {unLicense :: [Text]}
  deriving (Eq, Ord, Show)

instance FromJSON ComposerLicenses where
  parseJSON (Array t) = ComposerLicenses <$> parseJSON (Array t)
  parseJSON (String t) = pure $ ComposerLicenses [t]
  parseJSON _ = fail "Invalid schema for key 'license' in composer.json"

newtype ComposerJson = ComposerJson
  { license :: ComposerLicenses
  }
  deriving (Eq, Ord, Show)

-- | composer.json and its license key is documented
-- [here](https://getcomposer.org/doc/04-schema.md#license)
instance FromJSON ComposerJson where
  parseJSON = withObject "ComposerJson" $ \obj ->
    ComposerJson <$> obj .:? "license" .!= ComposerLicenses []

newtype CompPkg = CompPkg {pkgName :: Text}
  deriving (Eq, Ord, Show)

type CompGrapher = LabeledGrapher CompPkg CompLabel

data CompLabel
  = DepVersion Text
  | CompEnv DepEnvironment
  deriving (Eq, Ord, Show)

buildGraph :: ComposerLock -> Graphing Dependency
buildGraph lock = run . withLabeling toDependency $ do
  -- Composer never relies on a dev package to satisfy a production requirement.
  traverse_ (addDeps EnvProduction . satisfiedBy $ lockPackages lock) $ lockPackages lock
  traverse_ (addDeps EnvDevelopment . satisfiedBy $ lockPackages lock <> lockPackagesDev lock) $ lockPackagesDev lock
  where
    -- The lock file lists every installed package. A required name without an
    -- entry of its own is satisfied by the packages that provide or replace it,
    -- or by the root project, which is not a dependency.
    --
    -- '<>' prefers its left side, so a package's own entry takes precedence.
    satisfiedBy :: [CompDep] -> Map Text (Set CompPkg)
    satisfiedBy packages = Map.unionsWith (<>) (map ownName packages) <> Map.unionsWith (<>) (map substitutedNames packages)

    ownName :: CompDep -> Map Text (Set CompPkg)
    ownName dep = satisfies dep [depName dep]

    substitutedNames :: CompDep -> Map Text (Set CompPkg)
    substitutedNames dep = satisfies dep $ concatMap (maybe [] Map.keys) [depProvide dep, depReplace dep]

    -- Composer ignores case in package names. It lowercases the names in
    -- @require@, but keeps the case of a package's own @name@.
    satisfies :: CompDep -> [Text] -> Map Text (Set CompPkg)
    satisfies dep names = Map.fromList $ map (\name -> (Text.toLower name, Set.singleton . CompPkg $ depName dep)) names

    addDeps :: Has CompGrapher sig m => DepEnvironment -> Map Text (Set CompPkg) -> CompDep -> m ()
    addDeps env satisfiers dep = do
      let pkg = CompPkg (depName dep)
      _ <- Map.traverseWithKey (addEdge satisfiers pkg) (fromMaybe Map.empty $ depRequire dep)
      label pkg (DepVersion $ depVersion dep)
      label pkg (CompEnv env)
      direct pkg

    -- A package that provides or replaces a name it requires satisfies that
    -- requirement itself, so it does not depend on the name's other providers.
    addEdge :: Has CompGrapher sig m => Map Text (Set CompPkg) -> CompPkg -> Text -> Text -> m ()
    addEdge satisfiers pkg name _ =
      unless (isPlatformPackage name || Set.member pkg targets) $ traverse_ (edge pkg) targets
      where
        targets = Map.findWithDefault Set.empty (Text.toLower name) satisfiers

    toDependency :: CompPkg -> Set CompLabel -> Dependency
    toDependency pkg =
      foldr addLabel $
        Dependency
          { dependencyType = ComposerType
          , dependencyName = pkgName pkg
          , dependencyVersion = Nothing
          , dependencyLocations = []
          , dependencyEnvironments = mempty
          , dependencyTags = Map.empty
          }

    addLabel :: CompLabel -> Dependency -> Dependency
    addLabel (DepVersion ver) dep = dep{dependencyVersion = Just (CEq ver)}
    addLabel (CompEnv env) dep = insertEnvironment env dep

-- | Platform requirements (PHP itself, its extensions, system libraries and
-- Composer) come from the environment Composer runs in, not from a package
-- registry, so they are not dependencies. The names follow Composer's own
-- definition, @PLATFORM_PACKAGE_REGEX@ in
-- <https://github.com/composer/composer/blob/main/src/Composer/Repository/PlatformRepository.php>,
-- and like it ignore case. Its exact @php-@, @ext-@ and @lib-@ forms are
-- widened to prefixes, which is safe because registry package names always
-- have a vendor prefix (@vendor/name@), so a name with a @/@ is never one.
isPlatformPackage :: Text -> Bool
isPlatformPackage name =
  not ("/" `Text.isInfixOf` name) && (isPlatformName || hasPlatformPrefix)
  where
    lowerName = Text.toLower name
    isPlatformName = lowerName `elem` ["php", "hhvm", "composer", "composer-plugin-api", "composer-runtime-api"]
    hasPlatformPrefix = any (`Text.isPrefixOf` lowerName) ["php-", "ext-", "lib-"]
