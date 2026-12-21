module Strategy.Cargo.MetadataCmd (
  buildGraph,
  cargoGenLockfileCmd,
  cargoMetadataCmd,
  extractGitCommitHash,
  parseGitRepoUrl,
  reachable,
  FailedToGenLockFile (..),
  FailedToRetrieveCargoMetadata (..),
  RegeneratedUnparseableLockFile (..),
) where

import Control.Effect.Diagnostics (run)
import Control.Monad (guard)
import Data.Foldable (for_, traverse_)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.String.Conversion (toString, toText)
import Data.Text (Text, breakOn)
import Data.Text qualified as Text
import Diag.Diagnostic (ToDiagnostic (..))
import Effect.Exec (AllowErr (Never), Command (..))
import Effect.Grapher (direct, edge, label, withLabeling)
import Errata (Errata (..))
import Graphing (Graphing, shrinkRoots)
import Network.URI (parseURI, uriAuthority, uriPath, uriRegName)
import Path (Abs, File, Path)
import Strategy.Cargo.Types (CargoMetadata (..), NodeDepKind (..), NodeDependency (..), Package (..), PackageId (..), Resolve (..), ResolveNode (..))
import Types (DepEnvironment (EnvDevelopment, EnvProduction), DepType (CargoType, UnresolvedPathType), Dependency (..), VerConstraint (CEq), insertEnvironment)

cargoGenLockfileCmd :: Command
cargoGenLockfileCmd =
  Command
    { cmdName = "cargo"
    , cmdArgs = ["generate-lockfile"]
    , cmdAllowErr = Never
    , cmdEnvVars = Map.empty
    }

cargoMetadataCmd :: Command
cargoMetadataCmd =
  Command
    { cmdName = "cargo"
    , cmdArgs = ["metadata"]
    , cmdAllowErr = Never
    , cmdEnvVars = Map.empty
    }

newtype FailedToGenLockFile = FailedToGenLockFile (Path Abs File)
instance ToDiagnostic FailedToGenLockFile where
  renderDiagnostic (FailedToGenLockFile path) = do
    let header = "Could not generate lock file for cargo manifest: " <> toText path
    Errata (Just header) [] Nothing

newtype FailedToRetrieveCargoMetadata = FailedToRetrieveCargoMetadata (Path Abs File)
instance ToDiagnostic FailedToRetrieveCargoMetadata where
  renderDiagnostic (FailedToRetrieveCargoMetadata path) = do
    let header = "Could not retrieve machine readable cargo metadata for: " <> toText path
    Errata (Just header) [] Nothing

-- | Warning emitted when @cargo generate-lockfile@ replaced an unparseable
-- Cargo.lock so the metadata path could proceed. The second field carries
-- the rendered @cargo metadata@ failure that triggered the regeneration.
newtype RegeneratedUnparseableLockFile = RegeneratedUnparseableLockFile (Path Abs File, Text)

instance ToDiagnostic RegeneratedUnparseableLockFile where
  renderDiagnostic (RegeneratedUnparseableLockFile (path, reason)) = do
    let header =
          "Cargo.lock at "
            <> toText path
            <> " could not be parsed and `cargo metadata` failed. Regenerating the lockfile from the manifest and retrying. The `cargo metadata` failure was:\n"
            <> reason
    Errata (Just header) [] Nothing

-- | Extract the git repository host+path from a cargo source URL.
parseGitRepoUrl :: Text -> Maybe Text
parseGitRepoUrl src = do
  stripped <- Text.stripPrefix "git+" src
  uri <- parseURI (toString stripped)
  auth <- uriAuthority uri
  let host = toText (uriRegName auth)
      rawPath = Text.dropWhile (== '/') (toText (uriPath uri))
      cleanPath = fromMaybe rawPath (Text.stripSuffix ".git" rawPath)
  guard (not (Text.null host) && not (Text.null cleanPath))
  pure (host <> "/" <> cleanPath)

-- | Extract the commit hash from a cargo package source URL.
extractGitCommitHash :: Text -> Maybe Text
extractGitCommitHash src = do
  guard (Text.isPrefixOf "git+" src)
  let (_, fragment) = breakOn "#" src
  commit <- Text.stripPrefix "#" fragment
  guard (not (Text.null commit))
  pure commit

-- | A map from PackageId to the package's source URL (which contains the commit hash for git deps).
type PackageSourceMap = Map.Map PackageId Text

-- | Build a lookup from package ID to source URL from the packages list.
buildPackageSourceMap :: [Package] -> PackageSourceMap
buildPackageSourceMap = Map.fromList . concatMap toEntry
  where
    toEntry pkg = case pkgSourceUrl pkg of
      Just src -> [(pkgId pkg, src)]
      Nothing -> []

toDependency :: Bool -> PackageSourceMap -> PackageId -> Set CargoLabel -> Dependency
toDependency emitGitBackedLocators sourceMap pkg =
  foldr
    applyLabel
    Dependency
      { dependencyType = depType
      , dependencyName = depName
      , dependencyVersion = Just $ CEq depVersion
      , dependencyLocations = []
      , dependencyEnvironments = mempty
      , dependencyTags = Map.empty
      }
  where
    applyLabel :: CargoLabel -> Dependency -> Dependency
    applyLabel (CargoDepKind env) = insertEnvironment env

    parseDepKindAndProtocol :: Text.Text -> (PackageIdSourceKind, PackageIdSourceProtocol)
    parseDepKindAndProtocol src = case breakOn "+" . Text.takeWhile (/= ':') $ src of
      (protocol, "") -> ("", protocol)
      (kind, protocol) -> (kind, protocol)

    depType = case parseDepKindAndProtocol $ pkgIdSource pkg of
      ("path", _) -> UnresolvedPathType
      (_, "file") -> UnresolvedPathType
      -- A git type would be more correct, but it can't track the package name
      -- within a repo and has poor monorepo support, so CargoType is used.
      _ -> CargoType

    depName =
      let sourceUrl = Text.drop 2 $ snd $ breakOn "//" $ pkgIdSource pkg
       in case depType of
            UnresolvedPathType -> sourceUrl
            _
              | emitGitBackedLocators
              , Just repoUrl <- parseGitRepoUrl (pkgIdSource pkg) ->
                  repoUrl <> "#" <> pkgIdName pkg
            _ -> pkgIdName pkg

    depVersion = case (emitGitBackedLocators, untaggedGitCommitHash) of
      (True, Just commitHash) -> commitHash
      _ -> pkgIdVersion pkg

    -- Look up the commit hash for an untagged git dependency. The `git+` here
    -- is from the source URL (e.g. `git+https://github.com...`), not a git+ locator.
    untaggedGitCommitHash :: Maybe Text
    untaggedGitCommitHash = case ("git+" `Text.isPrefixOf` pkgIdSource pkg, "?tag=" `Text.isInfixOf` pkgIdSource pkg) of
      (True, False) -> do
        sourceUrl <- Map.lookup pkg sourceMap
        extractGitCommitHash sourceUrl
      _ -> Nothing

newtype CargoLabel = CargoDepKind DepEnvironment
  deriving (Eq, Ord, Show)

type PackageIdSourceKind = Text.Text
type PackageIdSourceProtocol = Text.Text

-- | Build the dependency graph from @cargo metadata@ output, classifying each
-- package by workspace-rooted reachability. Cargo resolves dev-dependencies
-- only for members, so "dev" never appears on a non-workspace edge -- hence no
-- "dev-deps of prod-deps" case. Cargo is the only strategy with per-edge
-- kinds; the shared 'hydrateDepEnvs' helper walks regardless of edge kind and
-- would mislabel a dev/build subtree as Production, so we roll our own
-- edge-filtered reachability here.
buildGraph :: Bool -> CargoMetadata -> Graphing Dependency
buildGraph emitGitBackedLocators meta = shrinkRoots $
  run . withLabeling (toDependency emitGitBackedLocators sourceMap) $ do
    traverse_ direct (metadataWorkspaceMembers meta)
    for_ nodes $ \node ->
      for_ (resolveNodeDeps node) $ \dep ->
        edge (resolveNodeId node) (nodePkg dep)
    for_ (Set.toList prodReachable) $ \pkg ->
      label pkg (CargoDepKind EnvProduction)
    for_ (Set.toList devReachable) $ \pkg ->
      label pkg (CargoDepKind EnvDevelopment)
    -- Lockfile residue (packages no workspace member reaches) still appears
    -- in the metadata graph; label it Production as documented rather than
    -- leaving the environment tag empty.
    let resolvedIds = Set.fromList (map resolveNodeId nodes)
        unreachable = resolvedIds `Set.difference` (prodReachable `Set.union` devReachable)
    for_ (Set.toList unreachable) $ \pkg ->
      label pkg (CargoDepKind EnvProduction)
  where
    sourceMap = buildPackageSourceMap $ metadataPackages meta
    nodes = resolvedNodes (metadataResolve meta)
    workspaceMembers = Set.fromList (metadataWorkspaceMembers meta)

    -- These predicates are not mutually exclusive: a dep declared in both
    -- [dependencies] and [dev-dependencies] on the same parent carries both
    -- a null and a non-null kind, so the edge feeds prodAdj *and* devSeeds.
    isProdEdge dep = any (isNothing . nodeDepKind) (nodeDepKinds dep)
    isDevEdge dep = any (isJust . nodeDepKind) (nodeDepKinds dep)

    -- Adjacency containing only edges whose parent declares the child as a
    -- normal dependency (at least one kind is null). Production reachability
    -- must only traverse these — a build or dev edge breaks the release chain.
    prodAdj =
      Map.fromList $
        map
          (\node -> (resolveNodeId node, map nodePkg . filter isProdEdge . resolveNodeDeps $ node))
          nodes

    -- Every edge in the metadata graph, for Development reachability.
    allAdj =
      Map.fromList $
        map (\node -> (resolveNodeId node, map nodePkg (resolveNodeDeps node))) nodes

    -- Targets of any non-null-kind edge. Each seeds a Development subtree:
    -- the target and all its transitive descendants are never linked into
    -- a release build.
    devSeeds =
      Set.fromList $
        map nodePkg $
          concatMap (filter isDevEdge . resolveNodeDeps) nodes

    prodReachable = reachable prodAdj workspaceMembers
    devReachable = reachable allAdj devSeeds

reachable :: Map.Map PackageId [PackageId] -> Set PackageId -> Set PackageId
reachable adj = go Set.empty . Set.toList
  where
    go visited [] = visited
    go visited (x : xs) =
      if Set.member x visited
        then go visited xs
        else
          let children = fromMaybe [] (Map.lookup x adj)
           in go (Set.insert x visited) (children ++ xs)
