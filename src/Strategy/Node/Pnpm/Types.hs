module Strategy.Node.Pnpm.Types (
  -- * Lockfile types
  PnpmLockfileBase (..),
  PnpmLockfileV4Or5 (..),
  PnpmLockfileV678 (..),
  PnpmLockfileV9 (..),
  PnpmLockfile (..),

  -- * Catalogs
  PnpmCatalogs (..),
  WorkspaceCatalogs (..),
  resolveCatalogVersion,

  -- * Snapshots
  SnapshotDepName,
  SnapShotDepRev,
  PnpmLockFileSnapshots (..),

  -- * Project map
  ProjectMap (..),
  ProjectMapDepMetadata (..),

  -- * Package data
  PackageData (..),
  Resolution (..),
  GitResolution (..),
  TarballResolution (..),
  RegistryResolution (..),
  DirectoryResolution (..),
  PlatformVariant (..),
  Platform (..),
  Floor (..),
  effectiveLibc,

  -- * Graph configuration
  LabelingMode (..),
  BuildGraphConfig (..),

  -- * Helpers
  withoutPeerDepSuffix,
  registryQualifiedVersion,
) where

import Control.Applicative ((<|>))
import Control.Monad (unless, void, when)
import Data.Aeson (FromJSON (..), withObject)
import Data.Aeson.Extra (TextLike (..))
import Data.Aeson.KeyMap (toHashMapText)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, isSpace)
import Data.HashMap.Strict qualified as HashMap
import Data.List.NonEmpty (NonEmpty)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Set qualified as Set
import Data.String.Conversion (toString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Void (Void)
import Data.Yaml (Object, Parser, (.!=), (.:), (.:?))
import Data.Yaml qualified as Yaml
import DepTypes (DepEnvironment)
import Text.Megaparsec (Parsec, between, eof, many, option, optional, parseMaybe, satisfy, sepBy1, takeWhile1P, takeWhileP, (<?>))
import Text.Megaparsec.Char (char)
import Text.Megaparsec.Char.Lexer (decimal)
import Text.Read (readMaybe)

-- | Pnpm Lockfile
--
-- Pnpm lockfile (v5) (in yaml) has the following shape (irrelevant fields omitted):
--
-- @
-- > lockFileVersion: 5.4
-- > importers:
-- >   .:
-- >     specifiers:
-- >       aws-sdk: ^2.0.0
-- >     dependencies:
-- >       aws-sdk: 2.1148.0
-- >     devDependencies:
-- >       react: 18.1.0
-- >
-- >   packages/a:
-- >     specifiers:
-- >       commander: 9.2.0
-- >     dependencies:
-- >       commander: 9.2.0
-- >
-- > packages:
-- >  /aws-sdk/2.1148.0:
-- >    dev: false
-- >    peerDependencies:
-- >      ...
-- >    dependencies:
-- >      buffer: 4.9.2
-- >
-- >  /react/18.1.0:
-- >    dev: true
-- >
-- >  /buffer/4.9.2:
-- >    dev: false
-- @
--
--  In this file,
--    * 'importers': refers to configurations imported\/specified via package.json.
--      * Key of 'importers' (e.g. \".\") refers to package.json filepath.
--        * 'specifier': refers to version constraint specified in package.json.
--        * 'dependencies': refer to direct and resolved production dependencies.
--        * 'devDependencies': refer to direct and resolved development dependencies,
--
--    * 'packages': lists all resolved dependencies (it does not include root level workspace package, or root package itself)
--      * Key of 'packages' refer (e.g. \"/buffer\/4.9.2:\") denotes name of dependency and resolved version.
--          - For dependency resolved via registry resolver, format is: \"/${dependencyName}\/${resolvedVersion}\".
--          - For dependency resolved via tarball resolver, format is: \"${Url}\".
--          - For dependency resolved via git resolver, format is: \"${Url}\".
--          - For dependency resolved via directory resolver, format is: \"file:${relativePath}\".
--
--
--  Pnpm lockfile (v6) differs (v5), in following manner:
--  -----------------------------------------------------
--
--    * 'importers' shape merges specifiers and version, in singular object:
--      @
--      > importers:
--      >    dependencies:
--      >      aws-sdk:
--      >        specifier: 2.1148.0
--      >        version: 2.1148.0
--      @
--
--    * Key of 'packages' refer (e.g. \"/buffer@4.9.2\") denotes name of dependency and resolved version using '@' separator
--        - For dependency resolved via registry resolver, format is: \"/${dependencyName}@${resolvedVersion}${peerDepsInParenthesis}\".
--      @
--      >   /ieee754@1.1.13:
--      >      resolution: {integrity: sha512...}
--      >      dev: false
--      >
--      >   /@clerk/nextjs@4.22.1(next@13.4.10)(react-dom@18.2.0)(react@18.2.0):
--      >       resolution: {integrity: sha512...}
--      @
--
--    * If project has set peerDependencies to be not auto installed, pnpm
--      by default, does not include them in the lockfile. So, no additional
--      work is required for newly introduced 'settings.autoInstallPeers' field.
--      This means, that if user has chosen, not to install peerDependencies, they
--      won't be included in the lock-file, so no additional work is required by fossa-cli.
--      Note that, fossa-cli by default includes peer dependencies.
--
--  References:
--    - [pnpm](https://pnpm.io/)
--    - [pnpm-lockfile](https://github.com/pnpm/pnpm/blob/5cfd6d01946edcce86f62580bddc788d02f93ed6/packages/lockfile-types/src/index.ts)
--    - [pnpm-lockfile-v6](https://github.com/pnpm/pnpm/pull/5810/files)

--
-- Lockfile types
--

-- | Shared fields present in all lockfile versions.
data PnpmLockfileBase = PnpmLockfileBase
  { lockfileImporters :: Map Text ProjectMap
  , lockfilePackages :: Map Text PackageData
  , lockfileRawVersion :: Text
  -- ^ Raw lockfileVersion string, used for warning about unsupported versions.
  }
  deriving (Show, Eq, Ord)

-- | Version-specific extension for v4\/v5 lockfiles.
newtype PnpmLockfileV4Or5 = PnpmLockfileV4Or5 PnpmLockfileBase
  deriving (Show, Eq, Ord)

-- | Version-specific extension for v6\/v7\/v8 lockfiles.
newtype PnpmLockfileV678 = PnpmLockfileV678 PnpmLockfileBase
  deriving (Show, Eq, Ord)

-- | Version-specific extension for v9+ lockfiles.
data PnpmLockfileV9 = PnpmLockfileV9
  { lockfileBase :: PnpmLockfileBase
  , lockfileSnapshots :: PnpmLockFileSnapshots
  , lockfileCatalogs :: PnpmCatalogs
  }
  deriving (Show, Eq, Ord)

-- | Pnpm lockfile, parameterized by version.
--
-- The type constructor encodes the version, so that each variant
-- carries only the data relevant to its format.
data PnpmLockfile
  = LockfileV4Or5 PnpmLockfileV4Or5
  | LockfileV678 PnpmLockfileV678
  | LockfileV9 PnpmLockfileV9
  deriving (Show, Eq, Ord)

--
-- Catalogs
--

-- | Catalogs keyed by catalog name, then package name. The default catalog
-- is stored under the name @default@, which is how @catalog:@ references
-- without a name resolve.
--
-- The lockfile and @pnpm-workspace.yaml@ spell catalogs differently, so each
-- has its own parser. The 'FromJSON' instance here reads the lockfile's
-- @catalogs@ section, where every entry records the locked version:
--
-- > catalogs:
-- >   default:
-- >     react:
-- >       specifier: ^18.0.0
-- >       version: 18.2.0
--
-- 'WorkspaceCatalogs' reads the workspace file, where entries are the
-- declared constraints. See: https://pnpm.io/catalogs
newtype PnpmCatalogs = PnpmCatalogs
  { catalogEntries :: Map Text (Map Text Text)
  }
  deriving (Show, Eq, Ord, Semigroup, Monoid)

instance FromJSON PnpmCatalogs where
  parseJSON = withObject "PnpmCatalogs" $ \o -> do
    parsed <- traverse parseCatalog (toHashMapText o)
    pure $ PnpmCatalogs (Map.fromList $ HashMap.toList parsed)
    where
      parseCatalog :: Yaml.Value -> Parser (Map Text Text)
      parseCatalog = withObject "Catalog" $ \entries ->
        (Map.fromList . HashMap.toList)
          <$> traverse (withObject "CatalogEntry" (.: "version")) (toHashMapText entries)

-- | Catalogs as declared in @pnpm-workspace.yaml@. The singular @catalog@
-- key is the default catalog and @catalogs@ holds the named ones, with each
-- entry a bare version constraint rather than a locked version:
--
-- > catalog:
-- >   react: ^18.0.0
-- > catalogs:
-- >   react17:
-- >     react: ^17.0.0
newtype WorkspaceCatalogs = WorkspaceCatalogs PnpmCatalogs
  deriving (Show, Eq, Ord)

instance FromJSON WorkspaceCatalogs where
  parseJSON = withObject "Pnpm workspace catalogs" $ \o -> do
    defaultCatalog <- o .:? "catalog"
    namedCatalogs <- o .:? "catalogs" .!= mempty
    pure $ WorkspaceCatalogs $ PnpmCatalogs $ maybe namedCatalogs (\catalog -> Map.insert "default" catalog namedCatalogs) defaultCatalog

-- | Resolve a @catalog:@ or @catalog:name@ reference to the catalog's entry
-- for the package. Any other version string is returned unchanged, as is a
-- reference to a catalog or package that is not declared.
--
-- >> resolveCatalogVersion catalogs "react" "catalog:" = "18.2.0"
-- >> resolveCatalogVersion catalogs "react" "catalog:missing" = "catalog:missing"
-- >> resolveCatalogVersion catalogs "react" "^18.0.0" = "^18.0.0"
resolveCatalogVersion :: PnpmCatalogs -> Text -> Text -> Text
resolveCatalogVersion (PnpmCatalogs catalogs) depName version = fromMaybe version $ do
  catalogName <- Text.stripPrefix "catalog:" version
  entries <- Map.lookup (if Text.null catalogName then "default" else catalogName) catalogs
  Map.lookup depName entries

--
-- Snapshots
--

type SnapshotDepName = Text

type SnapShotDepRev = Text

-- | Lockfile versions > 9 use snapshots to represent the dependency graph.
-- Example:
--   snapshots:
--
--     colorjs@0.1.9: {}
--
--     punycode@2.3.1: {}
--
--     uri-js@4.4.1:
--       dependencies:
--       punycode: 2.3.1
newtype PnpmLockFileSnapshots = PnpmLockFileSnapshots
  {snapshots :: HashMap.HashMap SnapshotDepName [(SnapshotDepName, SnapShotDepRev)]}
  deriving (Show, Eq, Ord, Semigroup, Monoid)

instance FromJSON PnpmLockFileSnapshots where
  parseJSON = withObject "Read PnpmLockFileSnapshots" $ \o ->
    do
      let readTransitiveDepPairs = withObject "Parse dependencies" $
            \ds -> do
              deps <- ds .:? "dependencies" .!= mempty
              optionalDeps <- ds .:? "optionalDependencies" .!= mempty
              pure . HashMap.toList $ deps <> optionalDeps
      snapshots <- traverse readTransitiveDepPairs o

      -- Snapshot keys include their resolved peer context. Keep that context
      -- until graph traversal is complete; stripping it here loses variants.
      pure $ PnpmLockFileSnapshots{snapshots = toHashMapText snapshots}

--
-- Project map
--

-- | The direct dependencies of one importer (workspace package).
--
-- pnpm lists optional dependencies separately only so that an install can skip
-- the ones its platform cannot use; for analysis they are direct dependencies
-- like any other, and leaving them out of the graph is what made platform
-- packages such as fsevents appear as unrelated transitive dependencies.
data ProjectMap = ProjectMap
  { directDependencies :: Map Text ProjectMapDepMetadata
  , directDevDependencies :: Map Text ProjectMapDepMetadata
  , configDependencies :: Map Text ProjectMapDepMetadata
  -- ^ pnpm config dependencies: real packages, installed into @node_modules/.pnpm-config@.
  , directOptionalDependencies :: Map Text ProjectMapDepMetadata
  }
  deriving (Show, Eq, Ord)

instance FromJSON ProjectMap where
  parseJSON = Yaml.withObject "ProjectMap" $ \obj ->
    ProjectMap
      <$> obj .:? "dependencies" .!= mempty
      <*> obj .:? "devDependencies" .!= mempty
      <*> obj .:? "configDependencies" .!= mempty
      -- The lockfile's packageManagerDependencies key (the pnpm version pnpm
      -- resolved for the project) is ignored: pnpm itself is not a dependency
      -- of the project and is not reported.
      <*> obj .:? "optionalDependencies" .!= mempty

newtype ProjectMapDepMetadata = ProjectMapDepMetadata
  { version :: Text
  }
  deriving (Show, Eq, Ord)

instance FromJSON ProjectMapDepMetadata where
  -- This is v5 lock format
  parseJSON (Yaml.String r) = pure $ ProjectMapDepMetadata r
  -- This is v6 lock format
  parseJSON (Yaml.Object obj) = ProjectMapDepMetadata <$> obj .: "version"
  parseJSON other = fail ("Invalid format; expected pure string or an object with a `version` field, got: " <> show other)

--
-- Package data
--

data PackageData = PackageData
  { isDev :: Bool
  , name :: Maybe Text -- only provided when non-registry resolver is used
  , resolution :: Resolution
  , dependencies :: Map Text Text
  , peerDependencies :: Map Text Text
  }
  deriving (Show, Eq, Ord)

instance FromJSON PackageData where
  parseJSON = Yaml.withObject "PackageData" $ \obj ->
    PackageData
      <$> (obj .:? "dev" .!= False)
      <*> obj .:? "name"
      <*> obj .: "resolution"
      -- A package's optional dependencies are edges like any other; see
      -- 'ProjectMap'.
      <*> ((<>) <$> (obj .:? "dependencies" .!= mempty) <*> (obj .:? "optionalDependencies" .!= mempty))
      <*> (obj .:? "peerDependencies" .!= mempty)

data Resolution
  = GitResolve GitResolution
  | RegistryResolve RegistryResolution
  | TarballResolve TarballResolution
  | DirectoryResolve DirectoryResolution
  | -- | A registry package version published with platform variants: pnpm
    -- 12.18 to 12.22 record it as
    -- @resolution: {type: variations, variants: [...]}@, one archive per
    -- platform plus the version's own archive, the variant whose @targets@ is
    -- @[{any: true}]@ (pnpm 12.23 removed the format). It is the package its
    -- key names, whichever archive a host installs. A variant with dependencies of its
    -- own has a snapshot of its own; see 'Strategy.Node.Pnpm.V9'.
    PlatformVariantsResolve [PlatformVariant]
  | -- | A platform binary rather than an npm package: pnpm 10.14+ records a
    -- runtime declared in @devEngines.runtime@ (e.g. @node\@runtime:24.19.0@)
    -- with @resolution: {type: variations, variants: [...]}@ whose variants are
    -- @type: binary@ downloads, one per platform, or with a single
    -- @type: binary@ resolution.
    BinaryResolve
  deriving (Show, Eq, Ord)

data GitResolution = GitResolution
  { gitUrl :: Text
  , revision :: Text
  }
  deriving (Show, Eq, Ord)

newtype TarballResolution = TarballResolution {tarballUrl :: Text} deriving (Show, Eq, Ord)

newtype RegistryResolution = RegistryResolution {integrity :: Text} deriving (Show, Eq, Ord)

newtype DirectoryResolution = DirectoryResolution {directory :: Text} deriving (Show, Eq, Ord)

-- | One archive of a package with platform variants, as pnpm reads it into a
-- @PlatformAssetResolution@ (pnpm/crates/lockfile/src/resolution/variants.rs
-- at v12.18.0).
data PlatformVariant = PlatformVariant
  { variantIsAny :: Bool
  -- ^ Whether a target is @{any: true}@: the archive of every host that no
  -- other variant matches.
  , variantPlatforms :: [Platform]
  -- ^ The targets @PlatformAssetTarget::platform@ reads as platforms: all
  -- but @{any: true}@ and those whose @libc@ is neither @glibc@ nor @musl@.
  }
  deriving (Show, Eq, Ord)

-- | A target platform, such as @{os: linux, cpu: x64, libcVersion: '2.28',
-- napi: 8}@. 'Strategy.Node.Pnpm.V9' also uses it for a host, whose floors
-- are the versions it has.
data Platform = Platform
  { platformOs :: Maybe Text
  , platformCpu :: Maybe Text
  , platformLibc :: Maybe Text
  -- ^ @glibc@ or @musl@. A Linux target without one is glibc.
  , platformLibcVersion :: Maybe Floor
  , platformOsVersion :: Maybe Floor
  , platformNapi :: Maybe Int
  , platformNodeAbi :: Maybe Text
  -- ^ @node-<abi>@ or @electron-<abi>@.
  , platformWasm32 :: Bool
  }
  deriving (Show, Eq, Ord)

-- | A version floor, written @'<major>.<minor>'@ or @'<major>'@.
data Floor = Floor Int Int
  deriving (Show, Eq, Ord)

-- | The C library, with none on Linux read as glibc.
effectiveLibc :: Platform -> Maybe Text
effectiveLibc platform = case platformLibc platform of
  Nothing -> if platformOs platform == Just "linux" then Just "glibc" else Nothing
  libc -> libc

instance FromJSON Resolution where
  parseJSON = Yaml.withObject "Resolution" $ \obj ->
    typedRes obj <|> gitRes obj <|> tarballRes obj <|> directoryRes obj <|> registryRes obj
    where
      -- A binary carries an @integrity@, so it is told apart by its @type@
      -- before the registry shape is tried.
      typedRes :: Object -> Parser Resolution
      typedRes obj = do
        resolutionType <- obj .: "type"
        case resolutionType :: Text of
          "binary" -> pure BinaryResolve
          "variations" -> variationsRes obj
          _ -> fail ("not a binary or variations resolution: " <> toString resolutionType)

      -- A runtime and a registry package with platform variants share
      -- @type: variations@. pnpm tells them apart with
      -- @VariationsResolution::is_runtime@
      -- (pnpm/crates/lockfile/src/resolution/variants.rs at v12.18.0): the
      -- archives are a runtime's when any variant's resolution is
      -- @type: binary@. Every other variations resolution is a registry
      -- package's, whatever its variants are (integrity only, a tarball URL,
      -- a git checkout) and even when it lists none. pnpm requires
      -- @variants@, and each variant's @resolution@ is an object.
      variationsRes :: Object -> Parser Resolution
      variationsRes obj = do
        variants :: [Object] <- obj .: "variants"
        variantTypes <- traverse variantType variants
        if Just "binary" `elem` variantTypes
          then pure BinaryResolve
          else PlatformVariantsResolve <$> traverse platformVariant variants

      variantType :: Object -> Parser (Maybe Text)
      variantType variant = do
        variantResolution <- variant .: "resolution"
        withObject "variant resolution" (.:? "type") variantResolution

      platformVariant :: Object -> Parser PlatformVariant
      platformVariant variant = do
        targets <- traverse targetPlatform =<< variant .: "targets"
        pure $ PlatformVariant (Nothing `elem` targets) (filter knownLibc (catMaybes targets))

      knownLibc :: Platform -> Bool
      knownLibc = maybe True (`elem` ["glibc", "musl"]) . platformLibc

      -- 'Nothing' for @{any: true}@.
      targetPlatform :: Object -> Parser (Maybe Platform)
      targetPlatform target = do
        isAny <- target .:? "any" .!= False
        if isAny then pure Nothing else Just <$> platformFields target

      platformFields :: Object -> Parser Platform
      platformFields target =
        Platform
          <$> target .:? "os"
          <*> target .:? "cpu"
          <*> target .:? "libc"
          <*> (traverse versionFloor =<< target .:? "libcVersion")
          <*> (traverse versionFloor =<< target .:? "osVersion")
          <*> target .:? "napi"
          <*> target .:? "nodeAbi"
          <*> target .:? "wasm32" .!= False

      versionFloor :: Text -> Parser Floor
      versionFloor value = maybe (fail $ "not a version floor: " <> toString value) pure $ parseMaybe floorParser value

      floorParser :: Parsec Void Text Floor
      floorParser = Floor <$> decimal <*> option 0 (char '.' *> decimal) <* eof

      directoryRes :: Object -> Parser Resolution
      directoryRes obj = DirectoryResolve . DirectoryResolution <$> obj .: "directory"

      registryRes :: Object -> Parser Resolution
      registryRes obj = RegistryResolve . RegistryResolution <$> obj .: "integrity"

      tarballRes :: Object -> Parser Resolution
      tarballRes obj = TarballResolve . TarballResolution <$> obj .: "tarball"

      gitRes :: Object -> Parser Resolution
      gitRes obj = GitResolve <$> (GitResolution <$> obj .: "repo" <*> obj .: "commit")

--
-- Version classification
--

-- | Internal version classifier used during JSON parsing.
data VersionClassifier
  = VersionV4Or5
  | VersionV678
  | VersionV9
  deriving (Show, Eq, Ord)

-- | Classify the lockfile version string.
--
-- >> classifyVersion (TextLike "5.4") = VersionV4Or5
-- >> classifyVersion (TextLike "9.0") = VersionV9
-- >> classifyVersion (TextLike "10.0") = VersionV9
classifyVersion :: TextLike -> Parser VersionClassifier
classifyVersion (TextLike ver) =
  case readMaybe (toString (Text.takeWhile isDigit ver)) :: Maybe Int of
    Nothing -> fail $ "expected numeric lockfileVersion, got: " <> show ver
    Just v
      | v >= 1 && v <= 5 -> pure VersionV4Or5
      | v >= 6 && v <= 8 -> pure VersionV678
      | v >= 9 -> pure VersionV9
      | otherwise -> fail $ "unsupported lockfileVersion: " <> show ver

-- | Parse the shared base fields (importers + packages) common to all versions.
parseBaseLockfile :: TextLike -> Object -> Parser PnpmLockfileBase
parseBaseLockfile (TextLike rawVer) obj = do
  -- Map pnpm non-workspace lockfile format to pnpm workspace lockfile format.
  --
  -- For lockfile without workspaces, the 'importers' field is not included in
  -- the lockfile. And 'dependencies' and 'devDependencies' are instead shown
  -- at the root level.
  --
  -- A project without a workspace is the same as having a single workspace at
  -- the path of \".\".
  importers <- obj .:? "importers" .!= mempty
  packages <- obj .:? "packages" .!= mempty
  dependencies <- obj .:? "dependencies" .!= mempty
  devDependencies <- obj .:? "devDependencies" .!= mempty
  optionalDependencies <- obj .:? "optionalDependencies" .!= mempty
  let virtualRootWs = ProjectMap dependencies devDependencies mempty optionalDependencies
  let refinedImporters =
        if Map.null importers
          then Map.insert "." virtualRootWs importers
          else importers
  pure $
    PnpmLockfileBase
      { lockfileImporters = refinedImporters
      , lockfilePackages = packages
      , lockfileRawVersion = rawVer
      }

-- | FromJSON for the sum type — reads 'lockfileVersion' and dispatches.
instance FromJSON PnpmLockfile where
  parseJSON = Yaml.withObject "pnpm-lock content" $ \obj -> do
    rawVer <- obj .:? "lockfileVersion" .!= (TextLike mempty)
    base <- parseBaseLockfile rawVer obj

    versionClass <- classifyVersion rawVer
    case versionClass of
      VersionV4Or5 -> pure $ LockfileV4Or5 $ PnpmLockfileV4Or5 base
      VersionV678 -> pure $ LockfileV678 $ PnpmLockfileV678 base
      VersionV9 -> do
        snapshots <- obj .:? "snapshots" .!= mempty
        catalogs <- obj .:? "catalogs" .!= mempty
        pure $
          LockfileV9 $
            PnpmLockfileV9
              { lockfileBase = base
              , lockfileSnapshots = snapshots
              , lockfileCatalogs = catalogs
              }

--
-- Graph configuration
--

-- | Whether to label direct dependencies so that 'hydrateDepEnvs'
-- propagates environments through the graph.
--
-- V9 lockfiles start with empty environments and rely on label
-- propagation. Older versions set environments inline from the @dev@ field.
data LabelingMode = LabelingOff | LabelingOn
  deriving (Show, Eq, Ord)

-- | Configuration for graph building.
--
-- Each field controls version-specific behavior:
--
--   - 'bgcGetPkgNameVersion': parse (name, version) from a package key
--   - 'bgcMkPkgKey': build a registry package key from (name, version)
--   - 'bgcToEnv': derive environment from @dev@ field (or ignore it for v9)
--   - 'bgcLabelingMode': whether to label direct deps for hydrateDepEnvs propagation
--   - 'bgcSnapshotEdges': additional edges from v9 snapshots, one set per host (empty for older versions)
--   - 'bgcCatalogs': catalog name -> (package name -> resolved version) mappings
data BuildGraphConfig = BuildGraphConfig
  { bgcGetPkgNameVersion :: Text -> Maybe (Text, Text)
  -- ^ Parse (name, version) from a package key
  , bgcMkPkgKey :: Text -> Text -> Text
  -- ^ Build a registry package key from (name, version)
  , bgcToEnv :: Bool -> Set.Set DepEnvironment
  -- ^ Derive environment from @dev@ field (or ignore for v9)
  , bgcLabelingMode :: LabelingMode
  -- ^ Whether to label direct deps for hydrateDepEnvs propagation
  , bgcSnapshotEdges :: Either [(SnapshotDepName, [(SnapshotDepName, SnapShotDepRev)])] (NonEmpty [(SnapshotDepName, [(SnapshotDepName, SnapShotDepRev)])])
  -- ^ Additional edges from v9 snapshots: the lockfile's own ('Left'), or,
  -- when it has platform variants' snapshots, one set for each host that
  -- installs different variants ('Right')
  , bgcCatalogs :: PnpmCatalogs
  -- ^ Catalog name -> (package name -> resolved version) mappings
  }

--
-- Helpers
--

-- | Strip peer dependency suffix from version strings.
--
-- >> withoutPeerDepSuffix "1.2.0" = "1.2.0"
-- >> withoutPeerDepSuffix "1.2.0(babel@1.0.0)" = "1.2.0"
withoutPeerDepSuffix :: Text -> Text
withoutPeerDepSuffix = fst . Text.breakOn "("

-- | The version of a package that pnpm 11.20+ resolved through a named
-- registry, from a version slot of the form @<registryName>:<semver>@ with
-- any peer and patch suffixes. Such a package is keyed @is-positive\@npmjs:1.0.0@,
-- and importers and snapshot dependencies refer to it as @npmjs:1.0.0@; its
-- version is @1.0.0@. Any other version form is 'Nothing'.
--
-- >> registryQualifiedVersion "npmjs:1.0.0" = Just "1.0.0"
-- >> registryQualifiedVersion "work:1.2.0(react@work:18.2.0)" = Just "1.2.0"
-- >> registryQualifiedVersion "link:../foo" = Nothing
-- >> registryQualifiedVersion "1.0.0" = Nothing
--
-- This follows pnpm's own reader of the version slot at v11.20.0: @parse()@
-- in @deps/path@, which cuts the trailing balanced @(...)@ groups and then
-- calls @parseRegistryQualifiedVersion@. The registry name is everything
-- before the first colon; it must match @/^[A-Z][\w.-]*$/i@ and not be one of
-- pnpm's reserved prefixes, so @file:@, @link:@, @npm:@, @runtime:@, URLs and
-- the like are not read as registries. The rest must be a version node-semver's
-- @valid()@ accepts, and is returned as written.
registryQualifiedVersion :: Text -> Maybe Text
registryQualifiedVersion = parseMaybe registryQualifiedVersionParser

registryQualifiedVersionParser :: Parsec Void Text Text
registryQualifiedVersionParser = do
  registryName <- Text.cons <$> satisfy isAsciiLetter <*> takeWhileP Nothing isRegistryNameChar <?> "registry name"
  when (registryName `elem` reservedVersionPrefixes) $ fail ("reserved version prefix: " <> toString registryName)
  void $ char ':'
  -- A valid version has no parenthesis, so the suffix starts at the first one.
  version <- takeWhileP Nothing (/= '(')
  void $ many balancedGroup
  eof
  unless (isNodeSemver version) $ fail ("not a valid semver version: " <> toString version)
  pure version
  where
    isRegistryNameChar c = isAsciiLetter c || isDigit c || c `elem` ['_', '.', '-']

    -- A peer suffix @(react\@18.2.0)@ or patch suffix @(patch_hash=...)@,
    -- whose peers may carry suffixes of their own.
    balancedGroup :: Parsec Void Text ()
    balancedGroup = between (char '(') (char ')') . void . many $ void (takeWhile1P Nothing (`notElem` ['(', ')'])) <|> balancedGroup

-- | pnpm's @RESERVED_VERSION_PREFIXES@: version-slot prefixes with a fixed
-- meaning, which a named registry may not use.
reservedVersionPrefixes :: [Text]
reservedVersionPrefixes =
  [ "bitbucket"
  , "catalog"
  , "custom"
  , "file"
  , "git"
  , "github"
  , "gitlab"
  , "http"
  , "https"
  , "jsr"
  , "link"
  , "npm"
  , "runtime"
  , "ssh"
  , "workspace"
  ]

-- | node-semver's @valid(version)@ with default options: at most 256
-- characters, surrounding whitespace ignored as JavaScript's @trim()@ does,
-- an optional @v@, and major, minor and patch numbers no larger than
-- @Number.MAX_SAFE_INTEGER@.
isNodeSemver :: Text -> Bool
isNodeSemver version =
  Text.length version <= 256
    && maybe False (all (<= maxSafeInteger)) (parseMaybe nodeSemverParser (Text.dropAround isJsWhitespace version))
  where
    maxSafeInteger :: Integer
    maxSafeInteger = 9007199254740991

    -- 'isSpace' covers JavaScript's whitespace except these three.
    isJsWhitespace c = isSpace c || c `elem` ['\xFEFF', '\x2028', '\x2029']

-- | node-semver's strict @FULL@ pattern, returning the major, minor and patch
-- numbers. Numbers have no leading zeros, nor do numeric prerelease
-- identifiers; build identifiers are any run of letters, digits and dashes.
nodeSemverParser :: Parsec Void Text [Integer]
nodeSemverParser = do
  void . optional $ char 'v'
  major <- numericIdentifier
  minor <- char '.' *> numericIdentifier
  patch <- char '.' *> numericIdentifier
  void . optional $ char '-' *> sepBy1 prereleaseIdentifier (char '.')
  void . optional $ char '+' *> sepBy1 identifierChars (char '.')
  eof
  pure [major, minor, patch]
  where
    identifierChars = takeWhile1P (Just "letter, digit or dash") (\c -> isAsciiLetter c || isDigit c || c == '-')

    numericIdentifier :: Parsec Void Text Integer
    numericIdentifier = do
      digits <- takeWhile1P (Just "digit") isDigit
      when (hasLeadingZero digits) $ fail "leading zero"
      maybe (fail "not a number") pure (readMaybe (toString digits))

    prereleaseIdentifier = do
      identifier <- identifierChars
      when (Text.all isDigit identifier && hasLeadingZero identifier) $ fail "leading zero in numeric prerelease identifier"

    hasLeadingZero digits = Text.length digits > 1 && "0" `Text.isPrefixOf` digits

isAsciiLetter :: Char -> Bool
isAsciiLetter c = isAsciiLower c || isAsciiUpper c
