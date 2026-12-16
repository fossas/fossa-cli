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
  ManifestAnalysis (..),
  enumerateWorkspaceMembers,
  analyzeManifests,
  reqSatisfies,
) where

import Control.Applicative ((<|>))
import Control.Effect.Diagnostics (Diagnostics, Has, warn)
import Data.Char qualified as Char
import Data.Function (on)
import Data.List (dropWhileEnd, foldl', intercalate, isPrefixOf, nub, nubBy, sortBy, unsnoc)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import Data.SemVer (fromText)
import Data.SemVer.Internal (Version (..))
import Data.Set qualified as Set
import Data.String.Conversion (toString, toText)
import Data.Text (Text, splitOn)
import Data.Text qualified as Text
import Diag.Diagnostic (ToDiagnostic (..))
import Discovery.Walk (WalkStep (WalkSkipSome), walk')
import Effect.ReadFS (ReadFS, doesFileExist, readContentsToml)
import Errata (Errata (..))
import Path (Abs, Dir, Path, dirname, filename, mkRelFile, parseAbsDir, stripProperPrefix, toFilePath, (</>))
import System.FilePattern qualified as FilePattern
import Toml (Result (Failure, Success), Table' (MkTable), Value, Value' (..), decode)
import Toml.Schema qualified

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
  }
  deriving (Eq, Show)

-- | Errors raised by 'parseCargoLock'.
data CargoLockError
  = -- | The input is not valid TOML (or does not fit the expected Cargo.lock structure).
    TomlParseError Text
  | -- | The lockfile version is missing or predates v3.
    UnsupportedVersion Int
  deriving (Eq, Show)

instance ToDiagnostic CargoLockError where
  renderDiagnostic (TomlParseError reason) = renderDiagnostic reason
  renderDiagnostic (UnsupportedVersion version) =
    Errata (Just ("unsupported Cargo.lock version " <> toText version)) [] Nothing

-- | Parse the contents of a Cargo.lock file.
parseCargoLock :: Text -> Either CargoLockError CargoLock
parseCargoLock contents =
  case decode contents of
    Failure errs -> Left $ TomlParseError $ Text.unlines (map toText errs)
    Success _ (RawLock mVersion rawPackages) ->
      checkVersion mVersion (map toPackage rawPackages)

checkVersion :: Maybe Int -> [CargoPackage] -> Either CargoLockError CargoLock
checkVersion mVersion packages
  | Nothing <- mVersion =
      Left (UnsupportedVersion 0)
  | Just version <- mVersion, version < 3 = Left (UnsupportedVersion version)
  | Just version <- mVersion =
      let warnings =
            if version > 4
              then
                [ "Cargo.lock version "
                    <> toText version
                    <> " is newer than the supported range (3-4); parsed on a best-effort basis."
                ]
              else []
       in Right (CargoLock version warnings packages)

-- | Split a "dependencies" entry into name and optional version, stripping a
-- trailing parenthesized source suffix first: "ansi_term" -> Nothing,
-- "ansi_term 0.12.1" -> Just "0.12.1".
parseDependencyString :: Text -> CargoDependency
parseDependencyString s =
  let plain = stripSourceSuffix s
      (prefix, version) = Text.breakOnEnd " " plain
   in if Text.null prefix
        then CargoDependency plain Nothing
        else CargoDependency (Text.stripEnd prefix) (Just version)

-- | Strip a trailing parenthesized source suffix from a "dependencies" entry;
-- an entry without a well-formed "(…)" group is returned unchanged.
stripSourceSuffix :: Text -> Text
stripSourceSuffix s =
  case Text.stripSuffix ")" s of
    Nothing -> s
    Just t ->
      let (beforeParen, _) = Text.breakOnEnd "(" t
          -- 'breakOnEnd' keeps the needle in its first component: drop the
          -- " (" that opens the source suffix.
          nameVer = fromMaybe beforeParen (Text.stripSuffix " (" beforeParen)
       in if Text.null nameVer then s else nameVer

-- ===========================================================================
-- Workspace manifest analysis
--
-- Given the directory 'findProjects' discovered as a Cargo project root, these
-- helpers determine (1) which directories are workspace members and (2) the
-- production / dev / build kinds with which each member declares dependencies.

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

-- | The result of analyzing every member manifest of a workspace.
data ManifestAnalysis = ManifestAnalysis
  { depKindMap :: Map.Map (CrateName, CrateName) (Set.Set DepKind)
  , depKindReqs :: Map.Map (CrateName, CrateName) [(Requirement, DepKind)]
  , manifestPathDeps :: Map.Map Text (Path Abs Dir)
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
      allDirs <- findManifestDirs rootDir excludes
      walkedMembers <- concat <$> traverse (memberFor globs) allDirs
      explicitMembers <- concat <$> traverse (explicitMember rootDir) (filter (not . hasGlobChars) globs)
      let members = walkedMembers ++ explicitMembers
          rootMember =
            case rootPackage rootM of
              Just name -> [WorkspaceMember name rootDir]
              Nothing -> []
      -- Sort for reproducibility (manifest analysis is order-independent).
      pure (sortBy (compare `on` memberDir) (nubBy ((==) `on` memberDir) (rootMember ++ members)))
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
  pure (combineMembers wsDeps perMember)

combineMembers :: Maybe (Map.Map Text Value) -> [(Text, Path Abs Dir, Map.Map Text Value)] -> ManifestAnalysis
combineMembers wsDeps perMember =
  let triples = map (\(name, dir, m) -> collectMemberDeps name dir m wsDeps) perMember
      (ks, paths, warns) = unzip3 triples
      kindMap =
        Map.unionsWith Set.union $
          map
            ( \klist ->
                Map.fromListWith Set.union $ do
                  (k, _, knd) <- klist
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
                          (k, Just r, knd) <- klist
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
      pathDeps = Map.unions (map Map.fromList paths)
      warnings = nub (concat warns)
   in ManifestAnalysis kindMap reqKinds pathDeps warnings

collectMemberDeps ::
  CrateName ->
  Path Abs Dir ->
  Map.Map Text Value ->
  Maybe (Map.Map Text Value) ->
  ([((Text, Text), Maybe Text, DepKind)], [(Text, Path Abs Dir)], [Text])
collectMemberDeps memberName memberDir m wsDeps =
  let perTable (knd, mTbl) =
        case mTbl of
          Nothing -> ([], [], [])
          Just tbl ->
            let entries = fmap (depEntry memberName memberDir knd wsDeps) (Map.toList tbl)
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
  Text ->
  Path Abs Dir ->
  DepKind ->
  Maybe (Map.Map Text Value) ->
  (Text, Value) ->
  ([((Text, Text), Maybe Text, DepKind)], [(Text, Path Abs Dir)], [Text])
depEntry memberName memberDir knd wsDeps (key, v) =
  let (crateName, warns) = resolveCrateName wsDeps key v
      req = depVersionReq wsDeps key v
      pathStr = vMap v >>= (\t -> t .!? "path" >>= vText)
      pathAbs = pathStr >>= resolveManifestPath memberDir
   in ( [((memberName, crateName), req, knd)]
      , case pathAbs of
          Just d -> [(crateName, d)]
          Nothing -> []
      , warns
      )

resolveCrateName :: Maybe (Map.Map Text Value) -> Text -> Value -> (Text, [Text])
resolveCrateName wsDeps key v =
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
        <> "' uses workspace inheritance but no matching [workspace.dependencies] entry was found; classified as Production."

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

-- | The operator a manifest version requirement was declared with.
data CargoReqOp
  = CaretReq
  | TildeReq
  | ReqEq
  | ReqGte
  | ReqLte
  | ReqGt
  | ReqLt
  deriving (Eq, Show)

-- | Whether a resolved crate version satisfies a member's manifest version
-- requirement, implementing Cargo's documented caret rules (pinned by the
-- reqSatisfies spec).
reqSatisfies :: Requirement -> Requirement -> Bool
reqSatisfies reqText resolvedText =
  case fromText resolvedText of
    Left _ -> False
    Right v ->
      let ver = (_versionMajor v, _versionMinor v, _versionPatch v)
          -- A requirement without a prerelease never matches a prerelease resolution.
          isPreRelease = not (null (_versionRelease v))
          matchesPart part =
            case parseCargoReq (Text.strip part) of
              Nothing -> False
              Just (op, parts) -> satisfiesCargoOp op parts ver && (not isPreRelease || "-" `Text.isInfixOf` part)
       in all matchesPart (splitOn "," reqText)

parseCargoReq :: Text -> Maybe (CargoReqOp, [Int])
parseCargoReq t =
  case parseVersionParts rest of
    Nothing -> Nothing
    Just parts -> Just (op, parts)
  where
    (op, rest) = pickReqOp t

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

parseVersionParts :: Text -> Maybe [Int]
parseVersionParts t
  | Text.null t = Nothing
  | otherwise =
      let parts = splitOn "." t
          parsed = traverse parseIntPart parts
       in if length parts > 3 then Nothing else parsed
  where
    parseIntPart :: Text -> Maybe Int
    parseIntPart p
      | Text.null p || not (Text.all Char.isDigit p) = Nothing
      | otherwise = Just (read (toString p))

satisfiesCargoOp :: CargoReqOp -> [Int] -> (Int, Int, Int) -> Bool
satisfiesCargoOp op parts v =
  case op of
    CaretReq -> v >= lower && maybe True (v <) caretUpper
    TildeReq -> v >= lower && v < upper
    ReqEq -> v == lower
    ReqGte -> v >= lower
    ReqLte -> v <= lower
    ReqGt -> v > lower
    ReqLt -> v < lower
  where
    (maj, mnr, pat) = padParts parts
    lower = (maj, mnr, pat)

    upper =
      case parts of
        (_ : _ : _) -> (maj, mnr + 1, 0)
        _ -> (maj + 1, 0, 0)

    caretUpper
      | maj > 0 = Just (maj + 1, 0, 0)
      | mnr > 0 = Just (0, mnr + 1, 0)
      | pat > 0 = Just (0, 0, pat + 1)
      | otherwise = Nothing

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
-- entry or a path dependency's @path = "..."@. A "/"-prefixed entry is
-- absolute and used directly; otherwise it is joined to @base@. Normalizing
-- via 'normalizePathStr' folds ".." (which path-pkg parsers reject), so an
-- out-of-tree entry like "../sibling" resolves outside the walked tree.
resolveManifestPath :: Path Abs Dir -> Text -> Maybe (Path Abs Dir)
resolveManifestPath base raw =
  parseAbsDir (normalizePathStr joined)
  where
    joined
      | Text.isPrefixOf "/" raw = toString raw
      | otherwise = toFilePath base <> "/" <> toString raw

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

-- | Pre-validation shape used by the TOML schema: the version is not yet
-- checked and dependency entries are still raw strings.
data RawLock = RawLock
  { rawVersion :: Maybe Int
  , rawPackages :: [RawPackage]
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
        <*> Toml.Schema.reqKey "package"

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
