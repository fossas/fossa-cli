module Strategy.Node.Pnpm.Workspace (
  PnpmWorkspace (..),
  readPnpmWorkspaceSettings,
  rebaseSetting,
  resolveCatalogReferences,
) where

import Control.Applicative ((<|>))
import Control.Effect.Diagnostics (Diagnostics, Has, fromEitherShow, recover)
import Control.Monad (guard, void)
import Data.Aeson (FromJSON (..), Object, Value (..), withObject, (.!=), (.:?))
import Data.Aeson.Key (Key)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseEither)
import Data.Char (isAsciiLower, isAsciiUpper)
import Data.Foldable (foldl')
import Data.Glob (Glob)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, listToMaybe, mapMaybe)
import Data.String.Conversion (toString, toText)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Void (Void)
import Discovery.Walk (findFileInAncestor)
import Effect.ReadFS (ReadFS, readContentsYaml)
import Path (Abs, Dir, File, Path, Rel, parent, parseAbsFile, toFilePath)
import Strategy.Node.PackageJson (PackageJson (..))
import Strategy.Node.Pnpm.Types (WorkspaceCatalogs (..), resolveCatalogVersion)
import System.FilePath qualified as FP
import Text.Megaparsec (Parsec, chunk, lookAhead, parseMaybe, satisfy, takeRest, takeWhileP)

newtype PnpmWorkspace = PnpmWorkspace {workspaceSpecs :: [Glob Rel]}
  deriving (Eq, Ord, Show)

instance FromJSON PnpmWorkspace where
  parseJSON = withObject "Pnpm Workspace" $
    \o -> PnpmWorkspace <$> o .:? "packages" .!= []

-- | Expand catalog references before package.json-only graph construction.
-- The nearest workspace file also covers scans started inside a member. Never
-- search beyond that file for a missing catalog: a nested workspace owns its
-- own catalog namespace. Values are declared constraints, not locked versions.
--
-- Catalogs are read separately from 'PnpmWorkspace' so malformed catalog
-- data cannot affect workspace discovery, which does not need them.
resolveCatalogReferences :: (Has ReadFS sig m, Has Diagnostics sig m) => Path Abs File -> PackageJson -> m (PackageJson, Maybe (Path Abs File))
resolveCatalogReferences manifest pkg
  | not (any (Text.isPrefixOf "catalog:") (Map.elems (packageDeps pkg) <> Map.elems (packageDevDeps pkg))) = pure (pkg, Nothing)
  | otherwise = do
      result <- recover $ do
        file <- findFileInAncestor (parent manifest) "pnpm-workspace.yaml"
        WorkspaceCatalogs catalogs <- readPnpmWorkspaceSettings file
        pure (resolve catalogs pkg, Just file)
      pure $ fromMaybe (pkg, Nothing) result
  where
    resolve catalogs package =
      package
        { packageDeps = Map.mapWithKey (resolveCatalogVersion catalogs) (packageDeps package)
        , packageDevDeps = Map.mapWithKey (resolveCatalogVersion catalogs) (packageDevDeps package)
        }

-- | Read the settings of a @pnpm-workspace.yaml@, with the local files its
-- @include@ index names merged in (pnpm 12.15+):
--
-- > include:
-- >   ./config/workspace.yaml: [packages]
-- >   ./config/catalog.yaml: [catalog]
--
-- This follows pnpm's @merge_local_includes@, and @load_includes@ with
-- @parse_fragment@ and @merge::merge@, in
-- @pnpm/crates/workspace/src/include.rs@ at v12.15.0:
--
-- * A source written as @./@ or @../@ is a local YAML file, resolved from the
--   workspace root. A spec with glob characters or without a @.yaml@ / @.yml@
--   extension is invalid to pnpm and is skipped here.
-- * Any other source is a config dependency, whose settings pnpm reads from
--   its installed package. A static scan cannot read them, so it is skipped.
--   pnpm forbids delegating @packages@ to a config dependency, so skipping one
--   never changes workspace membership.
-- * Each source's settings replace the root's, except that two mappings at
--   one key (only @catalogs@ in a valid workspace) are combined.
-- * Relative paths in a fragment are written from the fragment's directory and
--   re-expressed from the workspace root, see 'rebaseSetting'.
--
-- pnpm also checks that each setting has one owner and that a source defines
-- only the settings delegated to it, and refuses to install otherwise. In
-- every workspace it accepts, merging a source's settings regardless of its
-- delegation (@'*'@ or a list) gives the same result, so, like
-- @merge_local_includes@, this does not check ownership, and a source it cannot
-- read, or one pnpm would reject (not a mapping, or with its own @include@),
-- contributes nothing. Ownership also makes the order of sources irrelevant.
readPnpmWorkspaceSettings :: (FromJSON a, Has ReadFS sig m, Has Diagnostics sig m) => Path Abs File -> m a
readPnpmWorkspaceSettings file = do
  root <- readContentsYaml @Value file
  merged <- case root of
    Object settings -> case KeyMap.lookup includeKey settings of
      Nothing -> pure root
      Just index -> do
        let rootDir = parent file
        fragments <- traverse (readFragment rootDir) (localSources rootDir index)
        pure . Object $ foldl' mergeFragment (KeyMap.delete includeKey settings) (catMaybes fragments)
    _ -> pure root
  fromEitherShow $ parseEither parseJSON merged

includeKey :: Key
includeKey = "include"

-- | The local files an include index names. pnpm rejects an index that is not
-- a mapping; here it names no files.
localSources :: Path Abs Dir -> Value -> [Path Abs File]
localSources rootDir index = case index of
  Object sources -> mapMaybe (localSource rootDir . toText) (KeyMap.keys sources)
  _ -> []

-- | pnpm's @selector::parse_source@ for a local source.
localSource :: Path Abs Dir -> Text -> Maybe (Path Abs File)
localSource rootDir spec = do
  guard $ ("./" `Text.isPrefixOf` spec || "../" `Text.isPrefixOf` spec) && not (Text.any (`elem` ("*?[]{}" :: String)) spec)
  let specSegments = map toText . FP.splitDirectories $ toString spec
  -- Rust's @Path::extension@: the last component that is not @.@, and no
  -- extension for a dotfile such as @.yaml@.
  name <- listToMaybe . reverse $ filter (/= ".") specSegments
  let (base, extension) = FP.splitExtension (toString name)
  guard $ not (null base) && extension `elem` [".yaml", ".yml"]
  let Location drive segments = location rootDir
  parseAbsFile . FP.joinPath $ drive : map toString (normalizeSegments (segments <> specSegments))

readFragment :: (Has ReadFS sig m, Has Diagnostics sig m) => Path Abs Dir -> Path Abs File -> m (Maybe Object)
readFragment rootDir file = do
  fragment <- recover $ readContentsYaml @Value file
  pure $ case fragment of
    Just (Object settings) ->
      if KeyMap.member includeKey settings
        then Nothing
        else Just $ rebaseSettings (parent file) rootDir settings
    _ -> Nothing

-- | pnpm's @merge::merge_entry@.
mergeFragment :: Object -> Object -> Object
mergeFragment = KeyMap.foldrWithKey mergeEntry
  where
    mergeEntry key value merged = case (KeyMap.lookup key merged, value) of
      (Just (Object existing), Object entries) -> KeyMap.insert key (Object (KeyMap.union entries existing)) merged
      (Just (Object _), _) -> merged
      _ -> KeyMap.insert key value merged

-- | pnpm's @rebase::rebase_settings@: nothing moves for a fragment beside the
-- root manifest.
rebaseSettings :: Path Abs Dir -> Path Abs Dir -> Object -> Object
rebaseSettings fromDir toDir settings =
  if location fromDir == location toDir
    then settings
    else KeyMap.mapWithKey (rebaseSetting fromDir toDir) settings

-- | Rewrite the relative paths in the value of the setting @name@, written
-- from @fromDir@, to be written from @toDir@. This is pnpm's
-- @rebase::rebase_setting@ for the settings fossa reads: @packages@ globs, and
-- local specifiers in @catalog@ and @catalogs@. pnpm also moves path settings
-- such as @patchesDir@ and specifiers in @overrides@, which fossa does not
-- read.
--
-- > rebaseSetting /ws/config /ws "packages" ["../packages/*", "!../packages/skip"]
-- >   == ["packages/*", "!packages/skip"]
rebaseSetting :: Path Abs Dir -> Path Abs Dir -> Key -> Value -> Value
rebaseSetting fromDir toDir name value = case name of
  "packages" -> eachString (rebaseGlob from to) value
  "catalog" -> eachEntry (rewrite (rebaseSpecifier from to)) value
  "catalogs" -> eachEntry (eachEntry (rewrite (rebaseSpecifier from to))) value
  _ -> value
  where
    from = location fromDir
    to = location toDir

rewrite :: (Text -> Maybe Text) -> Value -> Value
rewrite rebase value = case value of
  String text -> maybe value String (rebase text)
  _ -> value

eachString :: (Text -> Maybe Text) -> Value -> Value
eachString rebase value = case value of
  Array items -> Array (fmap (rewrite rebase) items)
  _ -> rewrite rebase value

eachEntry :: (Value -> Value) -> Value -> Value
eachEntry visit value = case value of
  Object entries -> Object (fmap visit entries)
  _ -> value

-- | An absolute directory: its drive (@/@ on POSIX) and its lexically
-- normalized components.
data Location = Location FilePath [Text]
  deriving (Eq)

location :: Path Abs t -> Location
location path =
  let filePath = toFilePath path
   in Location (FP.takeDrive filePath) (normalizeSegments . map toText . FP.splitDirectories $ FP.dropDrive filePath)

-- | pnpm's @lexical_normalize@, for components below a drive.
normalizeSegments :: [Text] -> [Text]
normalizeSegments = reverse . foldl' step []
  where
    step acc segment = case segment of
      "" -> acc
      "." -> acc
      ".." -> drop 1 acc
      _ -> segment : acc

-- | @pathdiff::diff_paths(target, base)@ for normalized components.
relativeSegments :: [Text] -> [Text] -> Text
relativeSegments base target =
  let common = length . takeWhile id $ zipWith (==) base target
   in Text.intercalate "/" $ replicate (length base - common) ".." <> drop common target

-- | A path with forward slashes, relative to the directory @from@ names,
-- re-expressed from @to@. 'Nothing' across drives.
relativeTo :: Location -> Location -> Text -> Maybe Text
relativeTo (Location fromDrive from) (Location toDrive to) path = do
  guard $ fromDrive == toDrive
  pure . relativeSegments to . normalizeSegments $ from <> Text.splitOn "/" path

-- | pnpm's @rebase::rebase_path@: 'Nothing' for a path that does not move
-- with its file (absolute, under the home directory, or starting with an
-- environment variable). A leading @./@ is kept.
rebasePath :: Location -> Location -> Text -> Maybe Text
rebasePath from to value = do
  guard $ movesWithItsFile value
  relative <- relativeTo from to (Text.replace "\\" "/" value)
  pure $
    if Text.null relative
      then "."
      else
        if ("./" `Text.isPrefixOf` value || ".\\" `Text.isPrefixOf` value) && not ("." `Text.isPrefixOf` relative)
          then "./" <> relative
          else relative
  where
    movesWithItsFile path = case Text.uncons path of
      Nothing -> False
      Just (first, rest) -> not (first `elem` ("/\\~$" :: String) || hasDrivePrefix first rest)

-- | pnpm's @rebase::rebase_glob@: a negated glob keeps its @!@.
rebaseGlob :: Location -> Location -> Text -> Maybe Text
rebaseGlob from to glob = case Text.uncons glob of
  Just ('!', negated) -> ("!" <>) <$> rebasePath from to negated
  _ -> rebasePath from to glob

-- | pnpm's @rebase::rebase_specifier@ (@LocalSpec::parse_filesystem@ rendered
-- for @to@): a @file:@, @link:@ or path-prefixed catalog entry written
-- relative to @from@ is re-anchored to @to@. pnpm renders an absolute or @~/@
-- path in normalized form; it names the same place from any directory, so it
-- is kept as written here.
rebaseSpecifier :: Location -> Location -> Text -> Maybe Text
rebaseSpecifier from to value = do
  (protocol, path) <- parseMaybe localSpecifier (Text.replace "\\" "/" value)
  guard $ not ("/" `Text.isPrefixOf` path || "~/" `Text.isPrefixOf` path || startsWithDrive path)
  relative <- relativeTo from to path
  let rendered = if Text.null relative then "." else relative
  pure $
    if Text.null protocol
      then -- pnpm's @without_protocol@: a bare path must stay path-shaped.
        if isFilespec rendered then rendered else "./" <> rendered
      else protocol <> rendered

-- | A catalog entry naming a local path, after backslashes became slashes:
-- the protocol it is written with (empty for a bare path) and its path, read
-- the way pnpm's @normalize_specifier@ and @bare_path_is_unambiguous@ read
-- it. Slashes after a protocol make the path absolute, unless a drive, @~@ or
-- @.@ follows them (@file:/./deps/x@ is @./deps/x@).
localSpecifier :: Parsec Void Text (Text, Text)
localSpecifier = withProtocol <|> bare
  where
    withProtocol = do
      protocol <- chunk "file:" <|> chunk "link:"
      slashes <- takeWhileP Nothing (== '/')
      path <- takeRest
      let staysRelative = Text.null slashes || startsWithDrive path || maybe False ((`elem` ("~." :: String)) . fst) (Text.uncons path)
      pure (protocol, if staysRelative then path else "/" <> path)
    bare = do
      _ <- lookAhead (void (satisfy (`elem` ("./" :: String))) <|> void (chunk "~/"))
      path <- takeRest
      pure ("", path)

-- | pnpm's @is_filespec@, for a path with forward slashes.
isFilespec :: Text -> Bool
isFilespec path = case Text.uncons path of
  Just ('.', _) -> True
  Just ('/', _) -> True
  Just ('~', rest) -> "/" `Text.isPrefixOf` rest
  Just (first, rest) -> hasDrivePrefix first rest
  Nothing -> False

startsWithDrive :: Text -> Bool
startsWithDrive path = maybe False (uncurry hasDrivePrefix) (Text.uncons path)

hasDrivePrefix :: Char -> Text -> Bool
hasDrivePrefix first rest = (isAsciiUpper first || isAsciiLower first) && ":" `Text.isPrefixOf` rest
