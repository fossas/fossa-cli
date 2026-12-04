{-# LANGUAGE RecordWildCards #-}

-- | Dependency graph of a configured Buildroot project, from @make show-info@.
module Strategy.Buildroot.ShowInfo (
  BuildrootRelease (..),
  PackageType (..),
  ShowInfo (..),
  ShowInfoEntry (..),
  analyze,
  buildGraph,
  showInfoCmd,
) where

import Control.Algebra (run)
import Control.Effect.Diagnostics (Diagnostics, Has)
import Data.Aeson (FromJSON (parseJSON), withObject, withText, (.!=), (.:), (.:?))
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import DepTypes (
  DepEnvironment (EnvDevelopment, EnvOther, EnvProduction),
  DepType (BuildrootType),
  Dependency (..),
  VerConstraint (CEq),
 )
import Effect.Exec (AllowErr (Never), Command (..), Exec, execJson)
import Effect.Grapher (deep, direct, edge, evalGrapher)
import Graphing (Graphing)
import Path (Abs, Dir, Path)

-- | The Buildroot release a project was configured with, e.g. @2025.02.18@.
newtype BuildrootRelease = BuildrootRelease {unBuildrootRelease :: Text}
  deriving (Eq, Ord, Show)

-- | The @type@ of a @show-info@ entry.
data PackageType
  = -- | Cross-compiled and installed into the image.
    TargetPackage
  | -- | Built for the build machine; build tooling only.
    HostPackage
  | -- | A filesystem image generator, not a package.
    RootfsPackage
  | OtherPackageType Text
  deriving (Eq, Ord, Show)

-- | One entry of @make show-info@. The package name is the entry's key in 'ShowInfo'.
data ShowInfoEntry = ShowInfoEntry
  { entryType :: PackageType
  , entryVirtual :: Bool
  , entryVersion :: Maybe Text
  , entryDependencies :: [Text]
  , entryProvides :: [Text]
  }
  deriving (Eq, Ord, Show)

newtype ShowInfo = ShowInfo {unShowInfo :: Map Text ShowInfoEntry}
  deriving (Eq, Ord, Show)

instance FromJSON PackageType where
  parseJSON = withText "PackageType" $ \case
    "target" -> pure TargetPackage
    "host" -> pure HostPackage
    "rootfs" -> pure RootfsPackage
    other -> pure $ OtherPackageType other

instance FromJSON ShowInfoEntry where
  parseJSON = withObject "ShowInfoEntry" $ \obj ->
    ShowInfoEntry
      <$> obj .: "type"
      <*> obj .:? "virtual" .!= False
      <*> obj .:? "version"
      <*> obj .:? "dependencies" .!= []
      <*> obj .:? "provides" .!= []

instance FromJSON ShowInfo where
  parseJSON = fmap ShowInfo . parseJSON

-- | @make show-info@ evaluates every enabled package's makefile and prints one JSON object
-- describing them all. It only needs the project's @.config@, not a completed build.
showInfoCmd :: Command
showInfoCmd =
  Command
    { cmdName = "make"
    , cmdArgs = ["-s", "show-info"]
    , cmdAllowErr = Never
    , cmdEnvVars = Map.empty
    }

analyze :: (Has Exec sig m, Has Diagnostics sig m) => BuildrootRelease -> Path Abs Dir -> m (Graphing Dependency)
analyze release dir = buildGraph release <$> execJson dir showInfoCmd

-- | Builds the graph the way Buildroot's own @utils/generate-cyclonedx@ does:
--
-- * Only non-virtual @target@ and @host@ packages become nodes. @rootfs@ entries are image
--   generators with no name or version, and virtual packages are selection points with no
--   source of their own.
-- * A dependency on a virtual package is rewired to the packages that @provide@ it
--   (@libcurl -> openssl@ becomes @libcurl -> libopenssl@). A virtual package nothing provides
--   (@toolchain@) is dropped together with its edges.
-- * Unlike @generate-cyclonedx@, a virtual package with no declared provider is resolved
--   through its own dependencies, so releases that do not emit @provides@ and host virtual
--   packages (@host-zlib -> host-libzlib@) keep their edges.
-- * Packages nothing depends on are direct.
--
-- A package's makefile, patches and license metadata come from the Buildroot tree, so the same
-- package version differs between Buildroot releases. Revisions are therefore
-- @<release>#<version>@, giving locators of the form @buildroot+busybox$2025.02.18#1.37.0@.
--
-- Packages whose version is empty are defined by the Buildroot tree itself (skeleton,
-- initscripts, ...), so their revision is the bare Buildroot release: @buildroot+initscripts$2025.02.18@.
buildGraph :: BuildrootRelease -> ShowInfo -> Graphing Dependency
buildGraph release (ShowInfo entries) = run . evalGrapher $
  for_ (Map.toList packages) $ \(name, entry) -> do
    let dep = toDependency name entry
    if Set.member name transitive then deep dep else direct dep
    for_ (children name entry) $ \(childName, child) ->
      edge dep (toDependency childName child)
  where
    packages :: Map Text ShowInfoEntry
    packages = Map.filter isPackage entries

    isPackage :: ShowInfoEntry -> Bool
    isPackage ShowInfoEntry{..} =
      not entryVirtual && (entryType == TargetPackage || entryType == HostPackage)

    providers :: Map Text [Text]
    providers =
      Map.fromListWith (<>) $
        [(virtual, [name]) | (name, entry) <- Map.toList packages, virtual <- entryProvides entry]

    resolve :: Text -> [Text]
    resolve depName = case Map.lookup depName entries of
      Nothing -> []
      Just entry ->
        if entryVirtual entry
          then providersOf depName entry
          else [depName | Map.member depName packages]

    -- @provides@ is only emitted by Buildroot 2025.02.11+ (LTS) and 2026.02+, and never for host
    -- packages. Without it, the provider is found among the virtual package's own dependencies,
    -- where Buildroot's pkg-virtual infrastructure adds the selected provider.
    providersOf :: Text -> ShowInfoEntry -> [Text]
    providersOf name entry = case Map.findWithDefault [] name providers of
      [] -> filter (sameTypePackage entry) (entryDependencies entry)
      declared -> declared

    sameTypePackage :: ShowInfoEntry -> Text -> Bool
    sameTypePackage virtual depName =
      maybe False ((== entryType virtual) . entryType) (Map.lookup depName packages)

    children :: Text -> ShowInfoEntry -> [(Text, ShowInfoEntry)]
    children name entry =
      mapMaybe (\childName -> (childName,) <$> Map.lookup childName packages)
        . filter (/= name)
        . Set.toList
        . Set.fromList
        $ concatMap resolve (entryDependencies entry)

    transitive :: Set Text
    transitive = Set.fromList $ concatMap (map fst . uncurry children) (Map.toList packages)

    toDependency :: Text -> ShowInfoEntry -> Dependency
    toDependency name ShowInfoEntry{..} =
      Dependency
        { dependencyType = BuildrootType
        , dependencyName = name
        , dependencyVersion = Just . CEq $ revision entryVersion
        , dependencyLocations = []
        , dependencyEnvironments = Set.singleton (packageEnvironment entryType)
        , dependencyTags = Map.empty
        }

    revision :: Maybe Text -> Text
    revision = \case
      Just version | not (Text.null version) -> unBuildrootRelease release <> "#" <> version
      _ -> unBuildrootRelease release

-- | Host packages never ship on the device, so they are only reported with @--include-unused-deps@.
packageEnvironment :: PackageType -> DepEnvironment
packageEnvironment = \case
  TargetPackage -> EnvProduction
  HostPackage -> EnvDevelopment
  RootfsPackage -> EnvOther "rootfs"
  OtherPackageType other -> EnvOther other
