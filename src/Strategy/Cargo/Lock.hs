{-# LANGUAGE TemplateHaskell #-}

module Strategy.Cargo.Lock (
  CargoLock (..),
  CargoPackage (..),
  CargoDependency (..),
  CargoLockError (..),
  parseCargoLock,
  parseDependencyString,

  -- * Workspace manifest analysis
  WorkspaceMember (..),
  DepKind (..),
  LocalPackage (..),
  ManifestAnalysis (..),
  enumerateWorkspaceMembers,
  analyzeManifests,
  reqSatisfies,

  -- * Source-selection decision (pure, for the analyze-time fallback)
  StaticLockfileOutcome (..),
  staticLockfileOutcome,

  -- * Lockfile reading + static-analysis diagnostics (from Strategy.Cargo)
  readLockfile,
  lockfileToDeps,
  lockfileToMetadata,
  unresolvableDeps,
  MissingCargoLockFile (..),
  UnparseableCargoLockFile (..),
  FailedToReadCargoLockFile (..),
  FailedToParseCargoLockFile (..),
) where

import Control.Applicative ((<|>))
import Control.Effect.Diagnostics (Diagnostics, Has, context, warn)
import Control.Monad (guard, unless)
import Data.Char qualified as Char
import Data.Foldable (for_)
import Data.Function (on)
import Data.List (dropWhileEnd, find, foldl', intercalate, isPrefixOf, nub, nubBy, sortBy, unsnoc)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, mapMaybe, maybeToList)
import Data.SemVer (fromText)
import Data.SemVer.Internal (Identifier (..), Version (..))
import Data.Set qualified as Set
import Data.String.Conversion (toString, toText)
import Data.Text (Text, breakOn, splitOn)
import Data.Text qualified as Text
import Data.Void (Void)
import Diag.Diagnostic (ToDiagnostic (..), renderDiagnostic)
import Discovery.Walk (WalkStep (WalkSkipSome), walk')
import Effect.ReadFS (ReadFS, ReadFSErr (..), doesFileExist, readContentsText', readContentsToml)
import Errata (Errata (..))
import Graphing (Graphing)
import Path (Abs, Dir, File, Path, dirname, filename, mkRelFile, parseAbsDir, stripProperPrefix, toFilePath, (</>))
import Strategy.Cargo.MetadataCmd (buildGraph, reachable)
import Strategy.Cargo.Types (CargoMetadata (..), NodeDepKind (..), NodeDependency (..), Package (..), PackageId (..), Resolve (..), ResolveNode (..))
import System.FilePattern qualified as FilePattern
import Text.Megaparsec (Parsec, eof, parseMaybe)
import Text.Megaparsec.Char.Lexer qualified as Lexer
import Toml (Result (Failure, Success), Table' (MkTable), Value, Value' (..), decode)
import Toml.Schema qualified
import Types (Dependency (..), GraphBreadth (Complete, Partial))

type CrateName = Text

type Requirement = Text

-- | A parsed Cargo.lock file.
data CargoLock = CargoLock
  { lockVersion :: Int
  , lockWarnings :: [Text]
  , lockPackages :: [CargoPackage]
  }
  deriving (Eq, Show)

-- | A single [[package]] entry in a Cargo.lock file.
data CargoPackage = CargoPackage
  { packageName :: Text
  , packageVersion :: Maybe Text
  , packageSource :: Maybe Text
  , packageChecksum :: Maybe Text
  , packageDependencies :: [CargoDependency]
  }
  deriving (Eq, Show)

-- | A single entry of a [[package]] "dependencies" array.
data CargoDependency = CargoDependency
  { depName :: Text
  , depVersion :: Maybe Text
  , depSource :: Maybe Text
  }
  deriving (Eq, Show)

-- | A 'parseCargoLock' failure.
newtype CargoLockError
  = -- | Malformed TOML, or a schema shape that does not fit a Cargo.lock.
    TomlParseError Text
  deriving (Eq, Show)

instance ToDiagnostic CargoLockError where
  renderDiagnostic (TomlParseError reason) = renderDiagnostic reason

-- | The latest lockfile version this parser knows about.
latestKnownLockVersion :: Int
latestKnownLockVersion = 4

-- | Parse the contents of a Cargo.lock file.
--
-- Every layout Cargo has written parses; only malformed input is rejected.
--
--   * A missing top-level @version@ is a legacy lockfile, detected the way
--     Cargo detects it ('detectLockVersion'): a @\[metadata\]@ table with any
--     @"checksum "@ key is v1 (checksums in @\[metadata\]@, full @"name
--     version (source)"@ dependency strings); any other missing-version lock
--     is v2 (inline checksums, compact dependency strings).
--   * The oldest layout keeps the workspace root package in a @\[root\]@
--     table rather than a @\[\[package\]\]@ entry.
parseCargoLock :: Text -> Either CargoLockError CargoLock
parseCargoLock contents =
  case decode contents of
    Failure errs -> Left $ TomlParseError $ Text.unlines (map toText errs)
    Success _ rawLock
      | isNothing (rawRoot rawLock) && null (rawPackages rawLock) ->
          Left $ TomlParseError "Cargo.lock contains neither a [[package]] list nor a [root] table."
      | otherwise -> Right (lockFromRaw rawLock)

-- | The @\[root\]@ table of the oldest layout becomes an extra package appended
-- after the @\[\[package\]\]@ entries, unless one of the same name exists (not
-- expected in that layout, but cheap to guard).
lockFromRaw :: RawLock -> CargoLock
lockFromRaw raw = CargoLock version warnings packages
  where
    version = detectLockVersion (rawVersion raw) (rawMetadata raw)
    warnings = versionWarnings version
    declaredPackages = map toPackage (rawPackages raw)
    packages = case rawRoot raw of
      Nothing -> declaredPackages
      Just rootRaw ->
        let rootEntry = toPackage rootRaw
         in if any ((== packageName rootEntry) . packageName) declaredPackages
              then declaredPackages
              else declaredPackages ++ [rootEntry]

-- | A missing top-level @version@ is detected the way Cargo's
-- @ResolveVersion::detect@ does it -- a @\[metadata\]@ table with any key
-- beginning with @"checksum "@ marks a v1 lock (v1 checksums lived there,
-- under @"checksum <name> <version> (<source>)"@ keys); any other
-- missing-version lock is v2.
detectLockVersion :: Maybe Int -> Maybe (Map.Map Text Value) -> Int
detectLockVersion (Just version) _ = version
detectLockVersion Nothing mMetadata = case mMetadata of
  Just metadata | any (Text.isPrefixOf "checksum ") (Map.keys metadata) -> 1
  _ -> 2

-- | A best-effort notice for versions newer than 'latestKnownLockVersion'.
versionWarnings :: Int -> [Text]
versionWarnings version
  | version > latestKnownLockVersion =
      [ "Cargo.lock version "
          <> toText version
          <> " is newer than the latest known lockfile version ("
          <> toText latestKnownLockVersion
          <> "); parsed on a best-effort basis."
      ]
  | otherwise = []

-- | Split a "dependencies" entry into name, optional version, and optional
-- source.
parseDependencyString :: Text -> CargoDependency
parseDependencyString s =
  let (plain, source) = splitSourceSuffix s
      (prefix, version) = Text.breakOnEnd " " plain
   in if Text.null prefix
        then CargoDependency plain Nothing source
        else CargoDependency (Text.stripEnd prefix) (Just version) source

-- | Split a trailing parenthesized source suffix off a "dependencies" entry.
-- A malformed or unbalanced parentheses suffix is treated as no suffix.
splitSourceSuffix :: Text -> (Text, Maybe Text)
splitSourceSuffix s =
  case Text.stripSuffix ")" s of
    Nothing -> (s, Nothing)
    Just t ->
      let (beforeParen, source) = Text.breakOnEnd "(" t
          -- 'breakOnEnd' keeps the needle in its first component: drop the
          -- " (" that opens the source suffix.
          nameVer = fromMaybe beforeParen (Text.stripSuffix " (" beforeParen)
       in if Text.null nameVer then (s, Nothing) else (nameVer, Just source)

-- ===========================================================================
-- Workspace manifest analysis
--
-- Given the directory 'findProjects' discovered as a Cargo project root, these
-- helpers determine (1) which directories are workspace members and (2) the
-- production / dev / build kinds with which each member declares dependencies,
-- letting 'Strategy.Cargo' rebuild a 'CargoMetadata' without running
-- @cargo metadata@.
--
-- # Accepted gap
--
-- Dependency kinds are derived only from member manifests. A member-declared
-- edge carries the kind(s) its member declares; a non-member edge (a
-- non-member path dependency or a git package) inherits the child's
-- propagated kind set -- the union of the kind sets of every member edge that
-- reaches that child -- in 'lockfileToMetadata'. A package that no member edge
-- reaches (stale lockfile residue) therefore defaults to Production.

-- | A single workspace member: the @Cargo.toml@ directory plus the crate name
-- declared in its @\[package\]@ table.
data WorkspaceMember = WorkspaceMember
  { memberName :: CrateName
  , memberDir :: Path Abs Dir
  }
  deriving (Eq, Show)

-- | The kind of a dependency as declared in a member's manifest.
data DepKind
  = DepProd
  | DepDev
  | DepBuild
  deriving (Eq, Ord, Show)

-- | Which source a manifest dependency declaration points at. Used to keep
-- same-named declarations from different sources (for example a local path
-- package and a registry crate) apart when selecting kinds.
data DepSource
  = DepPath
  | DepGitUrl Text
  | DepRegistry
  deriving (Eq, Ord, Show)

data DepDecl = DepDecl
  { declReq :: Maybe Requirement
  , declKind :: DepKind
  , declSource :: DepSource
  }
  deriving (Eq, Show)

-- | The result of analyzing every member manifest of a workspace.
-- | A non-member local path package: its manifest directory plus the
-- name/version read from that manifest. Keyed by directory so two local
-- packages sharing a name (different versions/directories) stay distinct.
data LocalPackage = LocalPackage
  { localPackageName :: Text
  , localPackageVersion :: Maybe Text
  , localPackageDir :: Path Abs Dir
  }
  deriving (Eq, Ord, Show)

-- | The result of analyzing every member manifest of a workspace.
data ManifestAnalysis = ManifestAnalysis
  { depKindMap :: Map.Map (CrateName, CrateName) (Set.Set DepKind)
  , depKindReqs :: Map.Map (CrateName, CrateName) [(Requirement, DepKind)]
  , depDecls :: Map.Map (CrateName, CrateName) [DepDecl]
  , manifestLocalPackages :: [LocalPackage]
  , manifestMemberVersions :: Map.Map Text (Maybe Text)
  , manifestWarnings :: [Text]
  }
  deriving (Eq, Show)

-- | Enumerate the workspace members of the project rooted at @rootDir@.
enumerateWorkspaceMembers ::
  (Has ReadFS sig m, Has Diagnostics sig m) =>
  Path Abs Dir ->
  m [WorkspaceMember]
enumerateWorkspaceMembers rootDir = do
  rootM <- readContentsToml @(Map.Map Text Value) (rootDir </> $(mkRelFile "Cargo.toml"))
  case topTable rootM "workspace" of
    Nothing ->
      case rootPackage rootM of
        Just name -> pure [WorkspaceMember name rootDir]
        Nothing -> pure []
    Just ws -> do
      let globs = concatMap expandBraces (wsGlobs ws)
          excludes = concatMap expandBraces (wsExcludes ws)
          wsDeps = topTable rootM "workspace" >>= (\w -> w .!? "dependencies" >>= vMap)
      allDirs <- findManifestDirs rootDir excludes
      walkedMembers <- concat <$> traverse (memberFor globs) allDirs
      explicitMembers <- concat <$> traverse (explicitMember rootDir) (filter (not . hasGlobChars) globs)
      let members = walkedMembers ++ explicitMembers
          rootMember =
            case rootPackage rootM of
              Just name -> [WorkspaceMember name rootDir]
              Nothing -> []
          -- Sort for reproducibility (manifest analysis is order-independent).
          initial = sortBy (compare `on` memberDir) (nubBy ((==) `on` memberDir) (rootMember ++ members))
      expandImplicitPathMembers rootDir wsDeps excludes initial
  where
    memberFor globs d =
      case relPathStr rootDir d of
        Nothing -> pure []
        Just relStr ->
          -- Membership is decided by the member entries alone: per house
          -- policy (a deliberate divergence from 'cargo metadata'), exclusions
          -- prune only the search above, so a validly discovered manifest is
          -- always a member -- included even when also excluded.
          if any (globMatches relStr) globs
            then do
              m <- readContentsToml @(Map.Map Text Value) (d </> $(mkRelFile "Cargo.toml"))
              case rootPackage m of
                Just name -> pure [WorkspaceMember name d]
                Nothing -> pure []
            else pure []

    -- An explicit (non-glob) entry is resolved from the root directly (so
    -- out-of-tree entries work even though the walk never leaves 'rootDir')
    -- and reported as a warning rather than dropped silently when it fails.
    explicitMember dir entry =
      case resolveManifestPath dir entry of
        Nothing -> do
          warn (unresolvableMemberMsg entry)
          pure []
        Just d -> do
          let manifest = d </> $(mkRelFile "Cargo.toml")
          exists <- doesFileExist manifest
          if exists
            then do
              m <- readContentsToml @(Map.Map Text Value) manifest
              case rootPackage m of
                Just name -> pure [WorkspaceMember name d]
                Nothing -> do
                  warn (unresolvableMemberMsg entry)
                  pure []
            else do
              warn (unresolvableMemberMsg entry)
              pure []

-- | Cargo treats path dependencies inside the workspace directory as implicit
-- members unless excluded. Follow path dependencies transitively from known
-- members (including the root package and explicit out-of-tree entries); an
-- explicit entry still wins over an @exclude@ pattern because it is already in
-- 'initial'.
expandImplicitPathMembers ::
  (Has ReadFS sig m, Has Diagnostics sig m) =>
  Path Abs Dir ->
  Maybe (Map.Map Text Value) ->
  [Text] ->
  [WorkspaceMember] ->
  m [WorkspaceMember]
expandImplicitPathMembers rootDir wsDeps excludes initial = go initial (map memberDir initial) initial
  where
    go acc seen queue =
      case queue of
        [] -> pure (sortBy (compare `on` memberDir) acc)
        (mem : rest) -> do
          manifest <- readContentsToml @(Map.Map Text Value) (memberDir mem </> $(mkRelFile "Cargo.toml"))
          let (_, paths, _) = collectMemberDeps rootDir (memberName mem) (memberDir mem) manifest wsDeps
          added <- catMaybes <$> traverse (implicitMember seen) (nubBy ((==) `on` snd) paths)
          let seen' = seen ++ map memberDir added
          go (acc ++ added) seen' (rest ++ added)

    implicitMember seen (_, dir)
      | dir `elem` seen = pure Nothing
      | otherwise =
          case relPathStr rootDir dir of
            Nothing -> pure Nothing
            Just rel
              | isExcludedRel excludes rel -> pure Nothing
              | otherwise -> do
                  let manifest = dir </> $(mkRelFile "Cargo.toml")
                  exists <- doesFileExist manifest
                  if exists
                    then do
                      m <- readContentsToml @(Map.Map Text Value) manifest
                      pure $ WorkspaceMember <$> rootPackage m <*> pure dir
                    else pure Nothing

-- | Warning text for a workspace member entry that failed to resolve to a
-- manifest with a @\[package\]@ table.
unresolvableMemberMsg :: Text -> Text
unresolvableMemberMsg entry =
  "Cargo workspace member entry '" <> entry <> "' did not resolve to a manifest with a [package] table; omitted from the dependency graph."

analyzeManifests ::
  (Has ReadFS sig m, Has Diagnostics sig m) =>
  Path Abs Dir ->
  [WorkspaceMember] ->
  m ManifestAnalysis
analyzeManifests rootDir members = do
  rootM <- readContentsToml @(Map.Map Text Value) (rootDir </> $(mkRelFile "Cargo.toml"))
  let wsDeps = topTable rootM "workspace" >>= (\ws -> ws .!? "dependencies" >>= vMap)
  perMember <-
    traverse
      ( \mem -> do
          m <- readContentsToml @(Map.Map Text Value) (memberDir mem </> $(mkRelFile "Cargo.toml"))
          pure (memberName mem, memberDir mem, m)
      )
      members
  let wsVersion = topTable rootM "workspace" >>= (\ws -> ws .!? "package" >>= vMap >>= (.!? "version") >>= vText)
      base = combineMembers rootDir wsDeps perMember
      memberVersions = Map.fromList [(name, resolvePackageVersion wsVersion m) | (name, _, m) <- perMember]
  localPackages <- collectLocalPathDeps wsVersion rootDir wsDeps (manifestLocalPackages base)
  pure base{manifestLocalPackages = localPackages, manifestMemberVersions = memberVersions}

-- | Follow local path declarations through non-member manifests so nested local
-- packages resolve to their real directories (for example
-- @app -> libs/pathdep -> libs/nested@). Keyed by directory, so same-named
-- packages at different paths/versions are preserved. Dependency-kind
-- collection remains restricted to workspace members.
collectLocalPathDeps ::
  (Has ReadFS sig m, Has Diagnostics sig m) =>
  Maybe Text ->
  Path Abs Dir ->
  Maybe (Map.Map Text Value) ->
  [LocalPackage] ->
  m [LocalPackage]
collectLocalPathDeps wsVersion rootDir wsDeps seeds = go Set.empty initialKnown initialQueue
  where
    initialQueue = nub (map localPackageDir seeds)
    initialKnown = Map.fromList [(localPackageDir p, p) | p <- seeds]

    go _seen known [] = pure (sortBy (compare `on` localPackageDir) (Map.elems known))
    go seen known (dir : rest)
      | dir `Set.member` seen = go seen known rest
      | otherwise = do
          let manifestPath = dir </> $(mkRelFile "Cargo.toml")
              declared = Map.lookup dir known
          exists <- doesFileExist manifestPath
          if not exists
            then go (Set.insert dir seen) known rest
            else do
              m <- readContentsToml @(Map.Map Text Value) manifestPath
              let pkgName = rootPackage m <|> (localPackageName <$> declared)
                  resolved =
                    LocalPackage
                      <$> pkgName
                      <*> pure (resolvePackageVersion wsVersion m)
                      <*> pure dir
                  knownWithPkg = maybe known (\lp -> Map.insert dir lp known) resolved
                  (_, paths, _) = collectMemberDeps rootDir (fromMaybe "" (rootPackage m)) dir m wsDeps
                  newSeeds =
                    [ LocalPackage name Nothing childDir
                    | (name, childDir) <- paths
                    , not (Map.member childDir knownWithPkg)
                    , childDir /= dir
                    ]
                  known' = foldl' (\acc lp -> Map.insertWith (\_ old -> old) (localPackageDir lp) lp acc) knownWithPkg newSeeds
                  queue' = rest ++ [localPackageDir lp | lp <- newSeeds, not (Set.member (localPackageDir lp) seen)]
              go (Set.insert dir seen) known' queue'

-- | Read @[package].version@, falling back to the workspace package version
-- when the manifest declares @version.workspace = true@.
resolvePackageVersion :: Maybe Text -> Map.Map Text Value -> Maybe Text
resolvePackageVersion wsVersion m =
  case topTable m "package" >>= (.!? "version") of
    Just v ->
      vText v
        <|> if (vMap v >>= (.!? "workspace") >>= vBool) == Just True
          then wsVersion
          else Nothing
    Nothing -> Nothing

combineMembers :: Path Abs Dir -> Maybe (Map.Map Text Value) -> [(Text, Path Abs Dir, Map.Map Text Value)] -> ManifestAnalysis
combineMembers rootDir wsDeps perMember =
  let triples = map (\(name, dir, m) -> collectMemberDeps rootDir name dir m wsDeps) perMember
      (ks, paths, warns) = unzip3 triples
      kindMap =
        Map.unionsWith Set.union $
          map
            ( \klist ->
                Map.fromListWith Set.union $ do
                  (k, _, knd, _) <- klist
                  pure (k, Set.singleton knd)
            )
            ks
      reqKinds =
        let byReq :: Map.Map (Text, Text) (Map.Map Text (Set.Set DepKind))
            byReq =
              Map.unionsWith
                (Map.unionWith Set.union)
                ( map
                    ( \klist ->
                        Map.fromListWith (Map.unionWith Set.union) $ do
                          (k, Just r, knd, _) <- klist
                          pure (k, Map.singleton r (Set.singleton knd))
                    )
                    ks
                )
         in Map.map
              ( \(m :: Map.Map Text (Set.Set DepKind)) -> do
                  (r, set) <- Map.toList m
                  kd <- Set.toList set
                  pure (r, kd)
              )
              byReq
      declsMap =
        Map.unionsWith (flip (++)) $
          map
            ( \klist ->
                Map.fromListWith (++) $ do
                  (k, req, knd, src) <- klist
                  pure (k, [DepDecl req knd src])
            )
            ks
      localPackages =
        nubBy ((==) `on` localPackageDir) [LocalPackage name Nothing dir | (name, dir) <- concat paths]
      warnings = nub (concat warns)
   in ManifestAnalysis kindMap reqKinds declsMap localPackages Map.empty warnings

collectMemberDeps ::
  Path Abs Dir ->
  CrateName ->
  Path Abs Dir ->
  Map.Map Text Value ->
  Maybe (Map.Map Text Value) ->
  ([((Text, Text), Maybe Text, DepKind, DepSource)], [(Text, Path Abs Dir)], [Text])
collectMemberDeps rootDir memberName memberDir m wsDeps =
  let perTable (knd, mTbl) =
        case mTbl of
          Nothing -> ([], [], [])
          Just tbl ->
            let entries = fmap (depEntry rootDir memberName memberDir knd wsDeps) (Map.toList tbl)
                (entryKs, entryPaths, entryWarns) = unzip3 entries
             in (concat entryKs, concat entryPaths, concat entryWarns)
      (ks, paths, warns) = unzip3 (map perTable (allDepTables m))
   in (concat ks, concat paths, concat warns)

allDepTables :: Map.Map Text Value -> [(DepKind, Maybe (Map.Map Text Value))]
allDepTables m =
  [ (DepProd, m .!? "dependencies" >>= vMap)
  , (DepDev, m .!? "dev-dependencies" >>= vMap)
  , (DepBuild, m .!? "build-dependencies" >>= vMap)
  ]
    ++ concatMap fromTarget (Map.toList (fromMaybe Map.empty (topTable m "target")))
  where
    fromTarget (_, targetVal) =
      let t = fromMaybe Map.empty (vMap targetVal)
       in [ (DepProd, t .!? "dependencies" >>= vMap)
          , (DepDev, t .!? "dev-dependencies" >>= vMap)
          , (DepBuild, t .!? "build-dependencies" >>= vMap)
          ]

depEntry ::
  Path Abs Dir ->
  Text ->
  Path Abs Dir ->
  DepKind ->
  Maybe (Map.Map Text Value) ->
  (Text, Value) ->
  ([((Text, Text), Maybe Text, DepKind, DepSource)], [(Text, Path Abs Dir)], [Text])
depEntry rootDir memberName memberDir knd wsDeps (key, v) =
  let (crateName, warns) = resolveCrateName knd wsDeps key v
      req = depVersionReq wsDeps key v
      wsInherited = (vMap v >>= (.!? "workspace") >>= vBool) == Just True
      effective = if wsInherited then wsDeps >>= (.!? key) else Just v
      -- A workspace-inherited path is relative to the workspace root; a
      -- directly declared one is relative to the member's directory.
      (baseDir, pathStr)
        | wsInherited =
            (rootDir, wsDeps >>= (.!? key) >>= vMap >>= (.!? "path") >>= vText)
        | otherwise = (memberDir, vMap v >>= (.!? "path") >>= vText)
      pathAbs = pathStr >>= resolveManifestPath baseDir
      source = declSourceOf effective
   in ( [((memberName, crateName), req, knd, source)]
      , case pathAbs of
          Just d -> [(crateName, d)]
          Nothing -> []
      , warns
      )

declSourceOf :: Maybe Value -> DepSource
declSourceOf maybeVal =
  case maybeVal >>= vMap of
    Nothing -> DepRegistry
    Just tbl -> case tbl .!? "path" >>= vText of
      Just _ -> DepPath
      Nothing -> case tbl .!? "git" >>= vText of
        Just url -> DepGitUrl (normalizeGitUrl url)
        Nothing -> DepRegistry

normalizeGitUrl :: Text -> Text
normalizeGitUrl url =
  let noPrefix = fromMaybe url (Text.stripPrefix "git+" url)
      noQuery = fst (breakOn "?" (fst (breakOn "#" noPrefix)))
      noSlash = fromMaybe noQuery (Text.stripSuffix "/" noQuery)
   in fromMaybe noSlash (Text.stripSuffix ".git" noSlash)

resolveCrateName :: DepKind -> Maybe (Map.Map Text Value) -> Text -> Value -> (Text, [Text])
resolveCrateName knd wsDeps key v =
  case vText v of
    Just _ -> (key, [])
    Nothing ->
      let t = fromMaybe Map.empty (vMap v)
          pkg = t .!? "package" >>= vText
          ws = t .!? "workspace" >>= vBool
       in case ws of
            Just True ->
              case wsDeps >>= (.!? key) of
                Nothing -> (key, [warnMsg])
                Just entry -> (fromMaybe key (vMap entry >>= (\et -> et .!? "package" >>= vText)), [])
            _ -> (fromMaybe key pkg, [])
  where
    warnMsg =
      "Cargo manifest dependency '"
        <> key
        <> "' uses workspace inheritance but no matching [workspace.dependencies] entry was found; classified as "
        <> depKindLabel knd
        <> "."

depKindLabel :: DepKind -> Text
depKindLabel = \case
  DepProd -> "Production"
  DepDev -> "Development"
  DepBuild -> "Build"

depVersionReq :: Maybe (Map.Map Text Value) -> Text -> Value -> Maybe Text
depVersionReq wsDeps key v =
  case vMap v >>= (.!? "workspace") >>= vBool of
    Just True -> wsDeps >>= (.!? key) >>= versionReqOf
    _ -> versionReqOf v
  where
    versionReqOf :: Value -> Maybe Text
    versionReqOf x = vText x <|> (vMap x >>= (.!? "version") >>= vText)

-- ===========================================================================
-- Cargo version-requirement matching (pure)

-- | The form of a manifest version requirement, as parsed from its string.
data CargoReqOp
  = CaretReq
  | TildeReq
  | ReqEq
  | ReqGte
  | ReqLte
  | ReqGt
  | ReqLt
  | WildcardReq
  deriving (Eq, Show)

-- | Whether a resolved crate version satisfies a member's manifest version
-- requirement, implementing Cargo's version-requirement rules (pinned by the
-- reqSatisfies spec). A prerelease resolution only matches when some
-- comparator names the same major.minor.patch with a nonempty prerelease;
-- bound comparisons use SemVer ordering, so a prerelease bound admits newer
-- prereleases and the release itself, but not older prereleases.
reqSatisfies :: Requirement -> Requirement -> Bool
reqSatisfies reqText resolvedText =
  case fromText resolvedText of
    Left _ -> False
    Right candidate ->
      case traverse (parseCargoReq . Text.strip) (splitOn "," reqText) of
        Nothing -> False
        Just parsedReqs ->
          let candidatePre = not (null (_versionRelease candidate))
              candidateNums = [_versionMajor candidate, _versionMinor candidate, _versionPatch candidate]
              preReleaseAllowed =
                any
                  (\(_, nums, pre) -> length nums == 3 && nums == candidateNums && not (null pre))
                  parsedReqs
           in (not candidatePre || preReleaseAllowed)
                && all (\(op, nums, pre) -> satisfiesCargoOp op nums pre candidate) parsedReqs

-- | Parse one comma-separated comparator: its operator, numeric parts
-- (a trailing wildcard is stripped, keeping its presence flag), and its
-- prerelease identifiers. Build metadata is discarded.
parseCargoReq :: Text -> Maybe (CargoReqOp, [Int], [Identifier])
parseCargoReq t =
  let (op, rest) = pickReqOp (Text.strip t)
   in case parseVersionAndPre (Text.strip rest) of
        Nothing -> Nothing
        Just (parts, False, pre) -> Just (op, parts, pre)
        Just (parts, True, pre)
          | op == CaretReq && null pre -> Just (WildcardReq, parts, pre)
          | otherwise -> Nothing

-- | Split off build metadata (ignored), then the numeric part from the
-- prerelease part at the first '-'.
parseVersionAndPre :: Text -> Maybe ([Int], Bool, [Identifier])
parseVersionAndPre t
  | Text.null t = Nothing
  | otherwise =
      let (beforeBuild, _) = Text.breakOn "+" t
          (numeric, prePart) =
            case Text.breakOn "-" beforeBuild of
              (n, "") -> (n, Nothing)
              (n, rest) -> (n, Just (Text.drop 1 rest))
       in do
            (nums, wildcard) <- parseVersionParts numeric
            pre <- case prePart of
              Nothing -> pure []
              Just preText
                | Text.null preText -> Nothing
                | otherwise -> parsePreRelease preText
            pure (nums, wildcard, pre)

-- | Parse dot-separated prerelease identifiers: all-digit identifiers are
-- numeric, others are textual (letters, digits, hyphens only).
parsePreRelease :: Text -> Maybe [Identifier]
parsePreRelease = traverse parsePreIdentifier . splitOn "."
  where
    parsePreIdentifier :: Text -> Maybe Identifier
    parsePreIdentifier p
      | Text.null p = Nothing
      | Text.all Char.isDigit p = INum <$> parseDecimalInt p
      | Text.all (\c -> Char.isDigit c || Char.isAlpha c || c == '-') p = Just (IText p)
      | otherwise = Nothing

-- | Parse a non-negative decimal integer, consuming the whole input. Total:
-- anything that is not all decimal digits (or overflows the target type) is
-- 'Nothing'.
parseDecimalInt :: Integral a => Text -> Maybe a
parseDecimalInt = parseMaybe decimalIntP

decimalIntP :: Integral a => Parsec Void Text a
decimalIntP = Lexer.decimal <* eof

pickReqOp :: Text -> (CargoReqOp, Text)
pickReqOp t
  | Just r <- Text.stripPrefix ">=" t = (ReqGte, r)
  | Just r <- Text.stripPrefix "<=" t = (ReqLte, r)
  | Just r <- Text.stripPrefix "^" t = (CaretReq, r)
  | Just r <- Text.stripPrefix "~" t = (TildeReq, r)
  | Just r <- Text.stripPrefix "=" t = (ReqEq, r)
  | Just r <- Text.stripPrefix ">" t = (ReqGt, r)
  | Just r <- Text.stripPrefix "<" t = (ReqLt, r)
  | otherwise = (CaretReq, t)

-- | Parse the numeric part list. The 'Bool' is True when the last part was a
-- wildcard.
parseVersionParts :: Text -> Maybe ([Int], Bool)
parseVersionParts t
  | Text.null t = Nothing
  | otherwise =
      let parts = splitOn "." t
       in if length parts > 3
            then Nothing
            else case traverse parseIntPart parts of
              Just nums -> Just (nums, False)
              Nothing -> case unsnoc parts of
                Just (initParts, lastPart)
                  | isWildcard lastPart -> do
                      nums <- traverse parseIntPart initParts
                      pure (nums, True)
                _ -> Nothing
  where
    isWildcard p = p == "*" || Text.toLower p == "x"
    parseIntPart :: Text -> Maybe Int
    parseIntPart p
      | Text.null p || not (Text.all Char.isDigit p) = Nothing
      | otherwise = parseDecimalInt p

-- | Check one comparator against a resolved version. Partial comparators
-- use Cargo/semver's part-count bounds (a range, not a zero-padded
-- equality); a prerelease is attached to the lower bound only when all
-- three numeric parts are declared. 'Version' ordering ignores build
-- metadata and orders prereleases per SemVer.
satisfiesCargoOp :: CargoReqOp -> [Int] -> [Identifier] -> Version -> Bool
satisfiesCargoOp op parts pre candidate =
  case op of
    CaretReq -> candidate >= lower && candidate < caretUpperVersion
    TildeReq -> candidate >= lower && candidate < tildeUpperVersion
    ReqEq ->
      case parts of
        [_, _, _] -> candidate == lower
        [_, _] -> candidate >= lower && candidate < nextMinorVersion
        [_] -> candidate >= lower && candidate < nextMajorVersion
        _ -> False
    ReqGte -> candidate >= lower
    ReqLte ->
      case parts of
        [_, _, _] -> candidate <= lower
        [_, _] -> candidate < nextMinorVersion
        [_] -> candidate < nextMajorVersion
        _ -> False
    ReqGt ->
      case parts of
        [_, _, _] -> candidate > lower
        [_, _] -> (_versionMajor candidate, _versionMinor candidate) > (maj, mnr)
        [_] -> _versionMajor candidate > maj
        _ -> False
    ReqLt -> candidate < lower
    WildcardReq -> wildcardMatch
  where
    (maj, mnr, pat) = padParts parts
    lower = Version maj mnr pat (if length parts == 3 then pre else []) []
    nextMinorVersion = Version maj (mnr + 1) 0 [] []
    nextMajorVersion = Version (maj + 1) 0 0 [] []
    tildeUpperVersion =
      case parts of
        (_ : _ : _) -> nextMinorVersion
        _ -> nextMajorVersion
    caretUpperVersion =
      case parts of
        [m] -> Version (m + 1) 0 0 [] []
        [m, n] -> if m > 0 then Version (m + 1) 0 0 [] [] else Version 0 (n + 1) 0 [] []
        [m, n, p] ->
          if m > 0
            then Version (m + 1) 0 0 [] []
            else if n > 0 then Version 0 (n + 1) 0 [] [] else Version 0 0 (p + 1) [] []
        _ -> Version 0 0 0 [] []
    wildcardMatch =
      let v = (_versionMajor candidate, _versionMinor candidate, _versionPatch candidate)
       in case parts of
            [] -> True
            [m] -> v >= (m, 0, 0) && v < (m + 1, 0, 0)
            [m, n] -> v >= (m, n, 0) && v < (m, n + 1, 0)
            _ -> False

padParts :: [Int] -> (Int, Int, Int)
padParts =
  \case
    [a] -> (a, 0, 0)
    [a, b] -> (a, b, 0)
    [a, b, c] -> (a, b, c)
    _ -> (0, 0, 0)

-- ===========================================================================
-- Pure TOML value navigation helpers (private)

infixl 8 .!?
(.!?) :: Ord k => Map.Map k v -> k -> Maybe v
(.!?) = flip Map.lookup

topTable :: Map.Map Text Value -> Text -> Maybe (Map.Map Text Value)
topTable m key = m .!? key >>= vMap

rootPackage :: Map.Map Text Value -> Maybe Text
rootPackage m = topTable m "package" >>= (\p -> p .!? "name" >>= vText)

-- | The @[workspace]@ 'exclude' entries. House policy: exclusions prune the
-- search for member manifests ('findManifestDirs') but never remove a
-- validly discovered manifest from membership.
wsExcludes :: Map.Map Text Value -> [Text]
wsExcludes ws = fromMaybe [] (ws .!? "exclude" >>= vStringList)

wsGlobs :: Map.Map Text Value -> [Text]
wsGlobs ws = nub (concat (catMaybes [ws .!? "members" >>= vStringList, ws .!? "default-members" >>= vStringList]))

vMap :: Value -> Maybe (Map.Map Text Value)
vMap (Table' () (MkTable mp)) = Just (Map.map snd mp)
vMap _ = Nothing

vText :: Value -> Maybe Text
vText (Text' () t) = Just t
vText _ = Nothing

vBool :: Value -> Maybe Bool
vBool (Bool' () b) = Just b
vBool _ = Nothing

vStringList :: Value -> Maybe [Text]
vStringList (List' () xs) = Just (mapMaybe vText xs)
vStringList _ = Nothing

-- | Resolve a manifest path entry against @base@: a workspace @members@
-- entry or a path dependency's @path = "..."@. Normalizing via
-- 'normalizePathStr' folds ".." (which path-pkg parsers reject), so an
-- out-of-tree entry like "../sibling" resolves outside the walked tree.
resolveManifestPath :: Path Abs Dir -> Text -> Maybe (Path Abs Dir)
resolveManifestPath base raw =
  parseAbsDir (normalizePathStr joined)
  where
    joined
      | isAbsoluteEntry raw = toString raw
      | otherwise = toFilePath base <> "/" <> toString raw

isAbsoluteEntry :: Text -> Bool
isAbsoluteEntry raw =
  "/" `Text.isPrefixOf` raw
    || "\\\\" `Text.isPrefixOf` raw
    || drivePath raw
  where
    drivePath r = case Text.uncons r of
      Just (c, rest)
        | Char.isAlpha c
        , Just (':', rest') <- Text.uncons rest
        , Just (sep, _) <- Text.uncons rest' ->
            sep == '\\' || sep == '/'
      _ -> False

-- | Resolve "." and ".." segments in a path string, folding backslashes onto
-- forward slashes first (Cargo entries use forward slashes; POSIX never emits
-- them).
normalizePathStr :: String -> String
normalizePathStr s =
  let fs = map (\c -> if c == '\\' then '/' else c) s
      isAbs = case fs of
        ('/' : _) -> True
        _ -> False
      acc =
        foldl'
          ( \a seg ->
              case seg of
                "." -> a
                "" -> a
                ".." -> case unsnoc a of
                  Nothing -> a
                  Just (rest, _) -> rest
                _ -> a ++ [seg]
          )
          []
          (splitSlash fs)
   in (if isAbs then "/" else "") ++ intercalate "/" acc

splitSlash :: String -> [String]
splitSlash xs
  | '/' `notElem` xs = [xs]
  | otherwise =
      let (pre, rest) = break (== '/') xs
       in pre : splitSlash (drop 1 rest)

-- | Match a relative directory path against a workspace entry with
-- 'System.FilePattern' semantics. String-based (not a parsed 'Path Rel', which
-- rejects '..') so out-of-tree entries like "../sibling" are expressible,
-- mirroring "Discovery.Filters".
globMatches :: Text -> Text -> Bool
globMatches relStr glob = toString glob FilePattern.?== toString relStr

-- | Whether a slash-separated relative path is excluded by a workspace
-- @exclude@ entry. Cargo excludes everything beneath an excluded directory,
-- so an entry matching any ancestor prefix of the path excludes it too.
isExcludedRel :: [Text] -> Text -> Bool
isExcludedRel excludes rel =
  any (globMatches rel) excludes
    || any (\anc -> any (globMatches anc) excludes) (ancestorPaths rel)

-- | Proper ancestor directories of a slash-separated relative path, shallowest
-- first: @"libs/a/b"@ yields @["libs", "libs/a"]@.
ancestorPaths :: Text -> [Text]
ancestorPaths rel =
  let parts = splitOn "/" rel
   in [Text.intercalate "/" (take n parts) | n <- [1 .. length parts - 1]]

-- | Whether a workspace entry is a glob (contains a wildcard). Brace
-- alternation is expanded by 'expandBraces' before this is consulted.
hasGlobChars :: Text -> Bool
hasGlobChars e = any (`elem` toString e) ['*', '?', '[']

-- | Lexically expand one level of brace alternation in a workspace
-- member/exclude entry. Entries without braces, or with unbalanced/nested
-- braces, are returned unchanged and treated as an explicit path so a
-- resolution failure warns rather than drops silently.
expandBraces :: Text -> [Text]
expandBraces e =
  let (pre, rest) = Text.span (/= '{') e
   in if Text.null rest
        then [e]
        else
          let (content, suf) = Text.span (/= '}') (Text.drop 1 rest)
           in if Text.null suf || Text.elem '{' content
                then [e]
                else map (\alt -> pre <> alt <> Text.drop 1 suf) (Text.splitOn "," content)

-- | The relative slash-separated path of 'dir' below 'root' without a
-- trailing slash (so "crates/*" matches "crates/alpha"), or Nothing if 'dir'
-- is not properly contained in 'root'. Backslashes are normalised to forward
-- slashes (Cargo entries and 'globMatches' use forward slashes).
relPathStr :: Path Abs Dir -> Path Abs Dir -> Maybe Text
relPathStr root dir =
  case stripProperPrefix root dir of
    Nothing -> Nothing
    Just d -> Just (normalizedDirPath d)

-- | A directory's file path as a slash-separated string without a trailing
-- separator, for building dependency source URLs. No leading slash is
-- guaranteed — a Windows drive path normalizes to "C:/..." — so callers add
-- the leading "/" needed for cargo's "file:///C:/..." form. Backslashes are
-- folded BEFORE stripping the trailing separator: on Windows 'toFilePath'
-- ends with '\\', so stripping '/' first would leave a trailing slash.
normalizedDirPath :: Path b Dir -> Text
normalizedDirPath d =
  let rel = Text.replace "\\" "/" (toText d)
   in fromMaybe rel (Text.stripSuffix "/" rel)

-- | Recursively collect every directory under @root@ containing a @Cargo.toml@,
-- skipping @target@, hidden, @node_modules@, and @exclude@d directories.
-- Excluded dirs are not searched (hence not discovered); membership never
-- consults them (house policy, see 'enumerateWorkspaceMembers').
findManifestDirs ::
  (Has ReadFS sig m, Has Diagnostics sig m) =>
  Path Abs Dir ->
  [Text] ->
  m [Path Abs Dir]
findManifestDirs rootDir excludes = walk' visit rootDir
  where
    visit dir subdirs files =
      let hasToml = any ((== "Cargo.toml") . toString . filename) files
          prune = map (toText . toFilePath . dirname) $ filter (\sd -> not (shouldDescendDir sd) || isExcluded excludes sd) subdirs
       in pure (if hasToml then [dir] else [], WalkSkipSome prune)

    -- A subdir matching a workspace @exclude@ entry is pruned from the search.
    isExcluded :: [Text] -> Path Abs Dir -> Bool
    isExcluded excludes' sd =
      case relPathStr rootDir sd of
        Nothing -> False
        Just relStr -> any (globMatches relStr) excludes'

    shouldDescendDir :: Path Abs Dir -> Bool
    shouldDescendDir d =
      -- 'dirname' carries a trailing separator ('/' or '\\'); drop it so the
      -- literal comparisons below match.
      let name = dropWhileEnd (\c -> c == '/' || c == '\\') (toString (dirname d))
       in not ("." `isPrefixOf` name)
            && name /= "target"
            && name /= "node_modules"

-- ===========================================================================
-- Source-selection decision (pure, for the analyze-time fallback)

-- | The outcome of resolving a project's @Cargo.lock@ for a *static* analysis,
-- which has no fallback to @cargo metadata@ (a missing or unparseable
-- lockfile means the analysis must fail).
data StaticLockfileOutcome
  = -- | A @Cargo.lock@ exists and parsed successfully.
    StaticUseLockfile CargoLock
  | -- | No @Cargo.lock@ exists in the manifest directory.
    StaticMissingLockfile
  | -- | A @Cargo.lock@ exists but could not be parsed.
    StaticUnparseableLockfile CargoLockError
  deriving (Eq, Show)

staticLockfileOutcome :: Maybe (Either CargoLockError CargoLock) -> StaticLockfileOutcome
staticLockfileOutcome =
  \case
    Nothing -> StaticMissingLockfile
    Just (Left err) -> StaticUnparseableLockfile err
    Just (Right lock) -> StaticUseLockfile lock

-- | Pre-validation shape used by the TOML schema.
data RawLock = RawLock
  { rawVersion :: Maybe Int
  , rawPackages :: [RawPackage]
  , rawMetadata :: Maybe (Map.Map Text Value)
  -- ^ The optional @\[metadata\]@ table; v1 locks store their checksums there.
  , rawRoot :: Maybe RawPackage
  -- ^ The @\[root\]@ table of the oldest lockfile layout: the workspace root package.
  }
  deriving (Eq, Show)

data RawPackage = RawPackage
  { rawPackageName :: Text
  , rawPackageVersion :: Maybe Text
  , rawPackageSource :: Maybe Text
  , rawPackageChecksum :: Maybe Text
  , rawPackageDepStrings :: Maybe [Text]
  }
  deriving (Eq, Show)

instance Toml.Schema.FromValue RawLock where
  fromValue =
    Toml.Schema.parseTableFromValue $
      RawLock
        <$> Toml.Schema.optKey "version"
        <*> (fromMaybe [] <$> Toml.Schema.optKey "package")
        <*> Toml.Schema.optKey "metadata"
        <*> Toml.Schema.optKey "root"

instance Toml.Schema.FromValue RawPackage where
  fromValue =
    Toml.Schema.parseTableFromValue $
      RawPackage
        <$> Toml.Schema.reqKey "name"
        <*> Toml.Schema.optKey "version"
        <*> Toml.Schema.optKey "source"
        <*> Toml.Schema.optKey "checksum"
        <*> Toml.Schema.optKey "dependencies"

toPackage :: RawPackage -> CargoPackage
toPackage raw =
  CargoPackage
    { packageName = rawPackageName raw
    , packageVersion = rawPackageVersion raw
    , packageSource = rawPackageSource raw
    , packageChecksum = rawPackageChecksum raw
    , packageDependencies = maybe [] (map parseDependencyString) (rawPackageDepStrings raw)
    }

-- ===========================================================================
-- Lockfile reading + static-analysis diagnostics
--
-- These moved from "Strategy.Cargo". 'readLockfile', 'lockfileToDeps' and
-- 'lockfileToMetadata' form the lockfile-first analysis path; the four
-- diagnostic newtypes surface the lockfile errors that the static and dynamic
-- paths turn into warnings or fatals.

-- | Read and parse the @Cargo.lock@ in @manifestDir@, if one exists.
-- 'Nothing' means no lockfile is present; @Just (Left err)@ means a lockfile
-- is present but did not parse; @Just (Right lock)@ is the parsed lockfile.
-- A lockfile that cannot be read (an IO error) surfaces as @Left err@ instead
-- of aborting, so callers that cannot recover (the static path) can turn it
-- into a fatal while callers with a fallback (the 'analyze' path) can warn
-- and use @cargo metadata@ instead.
readLockfile :: Has ReadFS sig m => Path Abs Dir -> m (Either ReadFSErr (Maybe (Either CargoLockError CargoLock)))
readLockfile manifestDir = do
  let lockPath = manifestDir </> $(mkRelFile "Cargo.lock")
  exists <- doesFileExist lockPath
  if exists
    then do
      contents <- readContentsText' lockPath
      pure (contents >>= \text -> Right (Just (parseCargoLock text)))
    else pure (Right Nothing)

-- | Build the dependency graph from a parsed lockfile and workspace manifest
-- analysis, without running @cargo@. Shared by the lockfile paths of
-- 'analyze' and 'AnalyzeProject.analyzeProjectStaticOnly'.
lockfileToDeps ::
  ( Has Diagnostics sig m
  , Has ReadFS sig m
  ) =>
  Bool ->
  Path Abs Dir ->
  CargoLock ->
  m (Graphing Dependency, GraphBreadth)
lockfileToDeps emitGitBackedLocators manifestDir lock =
  context "Building dependency graph" $ do
    members <- enumerateWorkspaceMembers manifestDir
    analysis <- analyzeManifests manifestDir members
    let lockMemberNames = Set.fromList [packageName p | p <- lockPackages lock, isNothing (packageSource p)]
        missingMembers = filter (`Set.notMember` lockMemberNames) (nub (map memberName members))
    for_ (lockWarnings lock) warn
    for_ (manifestWarnings analysis) warn
    unless (null missingMembers) $ warn (missingMemberWarning manifestDir missingMembers)
    -- Unresolvable references are omitted from the graph by
    -- 'lockfileToMetadata'; surface them so a drifted/corrupt lockfile is
    -- visible rather than silently producing fewer edges.
    unless (null unresolvable) $ warn warning
    let graph = buildGraph emitGitBackedLocators (lockfileToMetadata lock members analysis)
        breadth = if null unresolvable && null missingMembers then Complete else Partial
    pure (graph, breadth)
  where
    unresolvable = unresolvableDeps lock
    warning :: Text
    warning =
      "Cargo.lock for project at "
        <> toText (toFilePath manifestDir)
        <> " references package(s) that match no [[package]] entry; omitted from the dependency graph: "
        <> Text.intercalate ", " unresolvable

missingMemberWarning :: Path Abs Dir -> [CrateName] -> Text
missingMemberWarning manifestDir names =
  "Cargo.lock for project at "
    <> toText (toFilePath manifestDir)
    <> " does not contain workspace member(s): "
    <> Text.intercalate ", " names
    <> "; their dependencies are omitted."

-- | Resolve a "dependencies" entry to the [[package]] it refers to.
--
-- A pinned version matches packages of that exact name and version only (no
-- name-only fallback). An unpinned entry matches by name. A source suffix
-- restricts the match to that source: exact first, then ignoring a trailing
-- @#fragment@ since git packages carry the commit in their source while the
-- dependency entry may omit it.
resolveDepPackage :: [CargoPackage] -> CargoDependency -> Maybe CargoPackage
resolveDepPackage packages dep =
  case candidates of
    [p] -> Just p
    _ -> Nothing
  where
    base =
      filter
        ( \p ->
            packageName p == depName dep
              && case depVersion dep of
                Just v -> packageVersion p == Just v
                Nothing -> True
        )
        packages
    candidates = case depSource dep of
      Just s ->
        let exact = filter ((== Just s) . packageSource) base
         in if null exact && not (Text.isInfixOf "#" s)
              then filter ((== Just s) . fmap stripFragment . packageSource) base
              else exact
      Nothing -> base
    stripFragment = fst . breakOn "#"

-- | Names of @Cargo.lock@ "dependencies" entries that match no [[package]]
-- entry (see 'resolveDepPackage'). Unresolvable references are omitted from
-- the graph built by 'lockfileToMetadata' rather than rendered as a phantom
-- vertex with an empty source; this exposes their names so the monadic callers
-- can warn. Deduplicated, in first-occurrence order.
unresolvableDeps :: CargoLock -> [CrateName]
unresolvableDeps lock =
  let packages = lockPackages lock
      resolves dep = isJust (resolveDepPackage packages dep)
   in nub (map depName (concatMap (filter (not . resolves) . packageDependencies) packages))

-- | Rebuild a 'CargoMetadata' from a parsed 'CargoLock' plus workspace manifest
-- analysis, so 'buildGraph' can be driven without running @cargo metadata@.
--
-- The 'PackageId's are constructed so that 'toDependency' classifies each
-- dependency exactly as it would for the equivalent @cargo metadata@ output:
--
--   * registry / sparse packages use their source string verbatim, yielding
--     'CargoType' with the crate name and version;
--   * git packages keep their source verbatim in the package list (so the
--     commit hash is available to 'toDependency' via the source map) while the
--     'PackageId' itself drops the @#commit@ fragment, so untagged git deps
--     surface the commit hash as their version and tagged deps keep the crate
--     version, matching the metadata path;
--   * workspace members and other path packages use an absolute @file://@
--     source (with a @path+@ prefix for members), yielding 'UnresolvedPathType'
--     with the absolute path as the dependency name.
--
-- Dependency edge kinds come from the manifest analysis: a dependency declared
-- by a workspace member carries one 'NodeDepKind' per kind whose declared
-- version requirement matches the lockfile entry's resolved version (so a
-- crate declared as both a @\[dependencies\]@ and a @\[build-dependencies\]@
-- dep at incompatible versions is labeled per version, not unioned across
-- them), plus the kind of every requirement-less declaration (such as a bare
-- path dependency), which can never be filtered by version. When no
-- requirement matches and there is no requirement-less declaration -- an
-- undeclared dependency, or a lockfile that drifted ahead of the manifest --
-- the union of all declared kinds is used instead. Edges whose parent is not a member
-- inherit the child's propagated kind set (Production when the child is
-- unreachable from any member) -- the documented, accepted gap (see the
-- module header of "Strategy.Cargo.Lock"). Edges whose dependency reference
-- matches no [[package]] entry in the lockfile are omitted entirely rather
-- than pointing at a phantom vertex; their names surface via 'unresolvableDeps'.
lockfileToMetadata :: CargoLock -> [WorkspaceMember] -> ManifestAnalysis -> CargoMetadata
lockfileToMetadata lock members analysis =
  CargoMetadata
    { metadataPackages = packages
    , metadataWorkspaceMembers = memberIds
    , metadataResolve = Resolve resolveNodes
    }
  where
    memberDirs = Map.fromList (map (\m -> (memberName m, memberDir m)) members)

    isMemberPath p =
      isNothing (packageSource p)
        && case Map.lookup (packageName p) memberDirs of
          Nothing -> False
          Just _ ->
            case Map.lookup (packageName p) (manifestMemberVersions analysis) of
              Just (Just v) -> packageVersion p == Just v
              _ -> True

    -- Cargo emits path sources with three slashes ("file:///C:/..." on a
    -- Windows drive path); 'normalizedDirPath' yields "C:/..." without the
    -- leading slash there, so add it (a no-op on POSIX).
    fileUrl :: Text -> Text -> Text
    fileUrl prefix dirPath =
      prefix <> (if "/" `Text.isPrefixOf` dirPath then dirPath else "/" <> dirPath)

    -- Resolve a source-less lock package to a local path directory. Multiple
    -- same-named local packages are disambiguated by version; a unique name
    -- keeps the name-only match.
    localDirFor :: CargoPackage -> Maybe (Path Abs Dir)
    localDirFor p =
      let candidates = filter ((== packageName p) . localPackageName) (manifestLocalPackages analysis)
       in case candidates of
            [] -> Nothing
            [lp] -> Just (localPackageDir lp)
            _ -> localPackageDir <$> find (\lp -> localPackageVersion lp == packageVersion p) candidates

    pkgIdentity p =
      let name = packageName p
          version = fromMaybe "*" (packageVersion p)
       in case packageSource p of
            Nothing ->
              case (isMemberPath p, Map.lookup name memberDirs) of
                (True, Just dir) -> (PackageId name version (fileUrl "path+file://" (normalizedDirPath dir)), Nothing)
                _ ->
                  case localDirFor p of
                    Just dir -> (PackageId name version (fileUrl "file://" (normalizedDirPath dir)), Nothing)
                    -- No member declared this path; fall back to a bare file
                    -- source so the dependency still resolves to
                    -- 'UnresolvedPathType'.
                    Nothing -> (PackageId name version ("file://" <> name), Nothing)
            Just src
              | "git+" `Text.isPrefixOf` src ->
                  -- Keep the query (?tag=/?branch=) but drop the trailing
                  -- #commit fragment from the id; the full source (with the
                  -- hash) is kept in the source map so 'toDependency' can
                  -- recover it.
                  let base = fst (breakOn "#" src)
                   in (PackageId name version base, Just src)
              | otherwise -> (PackageId name version src, Just src)

    labeled = map (\p -> (p, pkgIdentity p)) (lockPackages lock)

    -- (name, version, source) -> PackageId, keyed identically to the matched
    -- package so 'resolveDepPackage' picks the same entry.
    pkgKey p = (packageName p, fromMaybe "*" (packageVersion p), packageSource p)
    pidByKey = Map.fromList (map (\(p, (pid, _)) -> (pkgKey p, pid)) labeled)
    pkgById = Map.fromList (map (\(p, (pid, _)) -> (pid, p)) labeled)

    packageSourceKind :: CargoPackage -> DepSource
    packageSourceKind pkg = case packageSource pkg of
      Nothing -> DepPath
      Just src
        | "git+" `Text.isPrefixOf` src -> DepGitUrl (normalizeGitUrl src)
        | otherwise -> DepRegistry

    sourceMatches :: DepSource -> DepSource -> Bool
    sourceMatches declSrc targetSrc = case declSrc of
      DepPath -> targetSrc == DepPath
      DepRegistry -> targetSrc == DepRegistry
      DepGitUrl u -> case targetSrc of
        DepGitUrl v -> u == v
        _ -> False

    packages =
      map
        (\(_, (pid, srcUrl)) -> Package (pkgIdName pid) (pkgIdVersion pid) pid Nothing Nothing [] srcUrl)
        labeled

    memberIds = map (fst . snd) (filter (isMemberPath . fst) labeled)

    -- Adjacency: each lockfile package id -> the package ids it depends on,
    -- restricted to references that resolve to a real [[package]] entry.
    childMap =
      Map.fromListWith (++) $
        map
          (\(p, (pid, _)) -> (pid, mapMaybe resolveTarget (packageDependencies p)))
          labeled

    -- Seed the propagation: each member (root) edge pushes its declared kinds
    -- onto its child. A package is reachable from a root under a given kind
    -- iff some member declares it under that kind.
    seedEdges = do
      (p, _) <- labeled
      guard (isMemberPath p)
      dep <- packageDependencies p
      child <- maybeToList (resolveTarget dep)
      pure (child, nodeDepKindsSet p child dep)

    -- Per-package propagation of dependency kinds over the lockfile graph:
    -- every package reachable from a member edge acquires that edge's kind
    -- set, so a package's set is the union of the kind sets under which it
    -- is reachable. Each seed edge runs one plain worklist reachability walk
    -- (same idiom as "Strategy.Cargo.MetadataCmd"; the seen set guards
    -- against the cyclic lockfiles cargo permits via dev-dependency
    -- cycles). A package left with no set is unreachable from any member
    -- (stale lockfile residue) and is relabelled Production by
    -- 'nodeDepFor'.
    seedTargetsByKind =
      Map.fromListWith Set.union $ do
        (child, kinds) <- seedEdges
        knd <- Set.toList kinds
        pure (knd, Set.singleton child)
    propagated =
      Map.unionsWith Set.union $ do
        (knd, targets) <- Map.toList seedTargetsByKind
        pure $ Map.fromSet (const (Set.singleton knd)) (reachable childMap targets)

    resolveNodes =
      map
        (\(p, (pid, _)) -> ResolveNode pid (mapMaybe (nodeDepFor p) (packageDependencies p)))
        labeled

    -- 'Nothing' for a reference matching no [[package]] entry: it is omitted
    -- from the graph rather than rendered as a phantom vertex with an empty
    -- source; its name surfaces via 'unresolvableDeps'.
    --
    -- Edge kinds: a member edge keeps its declared kinds; a non-member edge
    -- inherits the child's propagated kind set (Production when the child is
    -- unreachable from any member).
    nodeDepFor p dep =
      fmap
        (\target -> NodeDependency target (kindsFor p target dep))
        (resolveTarget dep)

    kindsFor p target dep
      | isMemberPath p = map depKindToNdk (Set.toList (nodeDepKindsSet p target dep))
      | otherwise =
          case Map.lookup target propagated of
            Just set | not (Set.null set) -> map depKindToNdk (Set.toList set)
            _ -> [prodNdk]

    resolveTarget :: CargoDependency -> Maybe PackageId
    resolveTarget dep = do
      p <- resolveDepPackage (lockPackages lock) dep
      Map.lookup (pkgKey p) pidByKey

    -- Declared dependency kinds for a member edge, as a set of 'DepKind's.
    -- Declarations are filtered to the resolved package's source before
    -- per-version matching or union fallback, so same-named packages from
    -- different sources (a local path vs a registry crate) keep their own
    -- kinds.
    nodeDepKindsSet p target dep =
      let parentName = packageName p
          targetPkg = Map.lookup target pkgById
          targetName = maybe (depName dep) packageName targetPkg
          targetSource = maybe DepRegistry packageSourceKind targetPkg
          allDecls = Map.findWithDefault [] (parentName, targetName) (depDecls analysis)
          sourceDecls = filter (\d -> sourceMatches (declSource d) targetSource) allDecls
          relevant = if null sourceDecls then allDecls else sourceDecls
          resolvedVer = fromMaybe "*" (depVersion dep)
          unionKinds = case relevant of
            [] -> Set.singleton DepProd
            ds -> Set.fromList (map declKind ds)
          -- Requirement-less declarations (e.g. a bare path dep) always
          -- contribute their kind; they have no requirement to be matched
          -- against a lockfile version.
          versionlessKinds = Set.fromList [declKind d | d <- relevant, isNothing (declReq d)]
          perVersionKinds =
            Set.fromList $ do
              d <- relevant
              req <- maybeToList (declReq d)
              guard (reqSatisfies req resolvedVer)
              pure (declKind d)
          matchedKinds = Set.union versionlessKinds perVersionKinds
       in if isMemberPath p
            then if Set.null matchedKinds then unionKinds else matchedKinds
            else Set.empty

    depKindToNdk DepProd = prodNdk
    depKindToNdk DepDev = NodeDepKind (Just "dev") Nothing
    depKindToNdk DepBuild = NodeDepKind (Just "build") Nothing

    prodNdk = NodeDepKind Nothing Nothing

newtype MissingCargoLockFile = MissingCargoLockFile (Path Abs File)
instance ToDiagnostic MissingCargoLockFile where
  renderDiagnostic (MissingCargoLockFile path) = do
    let header =
          "Cannot analyze Cargo project statically: no Cargo.lock was found for cargo manifest: "
            <> toText path
            <> ". Static analysis reads Cargo.lock directly and cannot run `cargo metadata` to generate one."
    Errata (Just header) [] Nothing

newtype UnparseableCargoLockFile = UnparseableCargoLockFile (Path Abs File, Errata)
instance ToDiagnostic UnparseableCargoLockFile where
  renderDiagnostic (UnparseableCargoLockFile (path, reason)) = do
    let header =
          "Cannot analyze Cargo project statically: could not parse Cargo.lock for cargo manifest: "
            <> toText path
            <> ": "
            <> renderErrataReason reason
            <> "."
    Errata (Just header) [] Nothing

newtype FailedToReadCargoLockFile = FailedToReadCargoLockFile (Path Abs File, Errata)
instance ToDiagnostic FailedToReadCargoLockFile where
  renderDiagnostic (FailedToReadCargoLockFile (path, reason)) = do
    let header =
          "Could not read Cargo.lock for cargo manifest: "
            <> toText path
            <> ": "
            <> renderErrataReason reason
            <> ". Falling back to `cargo metadata`."
    Errata (Just header) [] Nothing

newtype FailedToParseCargoLockFile = FailedToParseCargoLockFile (Path Abs File, Errata)
instance ToDiagnostic FailedToParseCargoLockFile where
  renderDiagnostic (FailedToParseCargoLockFile (path, reason)) = do
    let header =
          "Could not parse Cargo.lock for cargo manifest: "
            <> toText path
            <> ": "
            <> renderErrataReason reason
            <> ". Falling back to `cargo metadata`."
    Errata (Just header) [] Nothing

-- | Render the human-readable text of an 'Errata' (its body, falling back to
-- its header) so it can be embedded in a single-line diagnostic header. The
-- 'Strategy.Cargo.Lock' and 'Effect.ReadFS' diagnostic instances only ever
-- populate the header and body, never source blocks.
renderErrataReason :: Errata -> Text
renderErrataReason (Errata{errataBody = Just body}) = body
renderErrataReason (Errata{errataHeader = Just header}) = header
renderErrataReason _ = ""
