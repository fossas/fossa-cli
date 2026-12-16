module Strategy.Node.Pnpm.Workspace (
  PnpmWorkspace (..),
  expandAlternations,
  readPnpmWorkspaceSettings,
  rebaseSetting,
  resolveCatalogReferences,
) where

import Control.Effect.Diagnostics (Diagnostics, Has, fromEitherShow, recover)
import Control.Monad (guard, void)
import Data.Aeson (FromJSON (..), Object, Value (..), withObject, (.!=), (.:?))
import Data.Aeson.Key (Key)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseEither)
import Data.Char (isAsciiLower, isAsciiUpper)
import Data.Foldable (foldl')
import Data.Glob (Glob, unsafeGlobRel)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.String.Conversion (toString, toText)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Void (Void)
import Discovery.Walk (findFileInAncestor)
import Effect.ReadFS (ReadFS, readContentsYaml, resolveFile)
import Path (Abs, Dir, File, Path, Rel, parent, parseAbsFile, toFilePath)
import Strategy.Node.PackageJson (PackageJson (..))
import Strategy.Node.Pnpm.Types (WorkspaceCatalogs (..), resolveCatalogVersion)
import System.FilePath qualified as FP
import Text.Megaparsec (Parsec, anySingle, between, chunk, eof, many, notFollowedBy, oneOf, parseMaybe, satisfy, sepBy1, some, takeWhile1P, takeWhileP, (<|>))
import Text.Megaparsec.Char (char)

newtype PnpmWorkspace = PnpmWorkspace {workspaceSpecs :: [Glob Rel]}
  deriving (Eq, Ord, Show)

instance FromJSON PnpmWorkspace where
  parseJSON = withObject "Pnpm Workspace" $
    \o -> PnpmWorkspace . map (unsafeGlobRel . toString) . concatMap expandAlternations <$> o .:? "packages" .!= []

-- | The globs a pnpm workspace @packages@ glob stands for, one per choice in
-- its alternations (@{a,b}@), which fossa's glob matching does not support:
--
-- > expandAlternations "packages/{a,b{c,d}}" == ["packages/a", "packages/bc", "packages/bd"]
--
-- pnpm 12.15.0 matches @packages@ with the @wax@ crate (0.7.0), in
-- @collect_glob_manifests@ (@pnpm/crates/workspace/src/projects/walk/glob.rs@).
-- A wax alternation is one or more non-empty sub-globs separated by commas,
-- and sub-globs can nest alternations. wax has no numeric ranges: @{1..3}@ is
-- an alternation of one literal sub-glob, @1..3@. A comma in a character
-- class (@[,]@) or escaped with a backslash is not a separator. A glob wax
-- cannot parse, such as one with an empty sub-glob (@{a,}@) or a comma
-- outside an alternation, makes pnpm stop with an error; it is kept as
-- written here.
expandAlternations :: Text -> [Text]
expandAlternations glob = fromMaybe [glob] $ parseMaybe (globExpansions <* eof) glob

type Parser = Parsec Void Text

-- | Every way to read a sequence of glob tokens.
globExpansions :: Parser [Text]
globExpansions = map mconcat . sequence <$> many globToken

globToken :: Parser [Text]
globToken = alternation <|> fmap pure (escaped <|> characterClass <|> literal)
  where
    alternation = concat <$> between (char '{') (char '}') (sepBy1 subGlob (char ','))
    subGlob = map mconcat . sequence <$> some globToken
    characterClass = (\body -> "[" <> body <> "]") <$> between (char '[') (char ']') (mconcat <$> some (escaped <|> takeWhile1P Nothing (`notElem` ("]\\" :: String))))
    literal = takeWhile1P Nothing (`notElem` ("{},[\\" :: String))

-- | A backslash and the character it escapes, kept as written.
escaped :: Parser Text
escaped = (\c -> toText ['\\', c]) <$> (char '\\' *> anySingle)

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
-- pnpm reads this file with @read_workspace_manifest@ in
-- @pnpm/crates/workspace/src/manifest.rs@ at v12.15.0, which merges the
-- includes through @load_includes@, @parse_fragment@ and @merge::merge@ in
-- @pnpm/crates/workspace/src/include.rs@. This follows it:
--
-- * A source written as @./@ or @../@ is a local YAML file, joined to the
--   workspace root and read through the file system, so a @..@ after a
--   symlinked directory leaves the symlink's target. A spec with glob
--   characters or without a @.yaml@ / @.yml@ extension is invalid to pnpm and
--   is skipped here.
-- * Any other source is a config dependency, whose settings pnpm reads from
--   its installed package. A static scan cannot read them, so it is skipped.
--   pnpm forbids delegating @packages@ to a config dependency, so skipping one
--   never changes workspace membership.
-- * Each source's settings replace the root's, except that two mappings at
--   one key (only @catalogs@ in a valid workspace) are combined.
-- * @packages@ globs in a fragment are written from the fragment's directory,
--   taken lexically from the spec as pnpm does, and re-expressed from the
--   workspace root, see 'rebaseSetting'.
--
-- pnpm also checks that each setting has one owner and that a source defines
-- only the settings delegated to it, and refuses to install otherwise. In
-- every workspace it accepts, merging a source's settings regardless of its
-- delegation (@'*'@ or a list) gives the same result, so, like pnpm's
-- @merge_local_includes@, this does not check ownership, and a source it
-- cannot read, or one pnpm would reject (not a mapping, or with its own
-- @include@), contributes nothing. Ownership also makes the order of sources
-- irrelevant.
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

-- | A local include source: its spec as written, and the directory it names,
-- lexically normalized, that its relative paths are written from.
data LocalSource = LocalSource Text (Path Abs Dir)

-- | The local files an include index names. pnpm rejects an index that is not
-- a mapping; here it names no files.
localSources :: Path Abs Dir -> Value -> [LocalSource]
localSources rootDir index = case index of
  Object sources -> mapMaybe (localSource rootDir . toText) (KeyMap.keys sources)
  _ -> []

-- | pnpm's @selector::parse_source@ for a local source.
localSource :: Path Abs Dir -> Text -> Maybe LocalSource
localSource rootDir spec = do
  guard . isJust $ parseMaybe localSpec spec
  let specSegments = map toText . FP.splitDirectories $ toString spec
  -- Rust's @Path::extension@: the last component that is not @.@, and no
  -- extension for a dotfile such as @.yaml@.
  name <- listToMaybe . reverse $ filter (/= ".") specSegments
  let (base, extension) = FP.splitExtension (toString name)
  guard $ not (null base) && extension `elem` [".yaml", ".yml"]
  let Location drive segments = location rootDir
  file <- parseAbsFile . FP.joinPath $ drive : map toString (normalizeSegments (segments <> specSegments))
  pure $ LocalSource spec (parent file)

-- | A local source spec as @selector::parse_source@ accepts it: @./@ or @../@,
-- then no glob characters.
localSpec :: Parser ()
localSpec = (chunk "./" <|> chunk "../") *> takeWhileP Nothing (`notElem` ("*?[]{}" :: String)) *> eof

readFragment :: (Has ReadFS sig m, Has Diagnostics sig m) => Path Abs Dir -> LocalSource -> m (Maybe Object)
readFragment rootDir (LocalSource spec fragmentDir) = do
  fragment <- recover $ readContentsYaml @Value =<< resolveFile rootDir spec
  pure $ case fragment of
    Just (Object settings) ->
      if KeyMap.member includeKey settings
        then Nothing
        else Just $ rebaseSettings fragmentDir rootDir settings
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
-- @rebase::rebase_setting@ for @packages@, the only path-bearing setting that
-- changes what fossa reports. pnpm also moves path settings such as
-- @patchesDir@, and local specifiers in catalogs and @overrides@; fossa never
-- resolves a local specifier, so moving one would not change its result.
--
-- > rebaseSetting /ws/config /ws "packages" ["../packages/*", "!../packages/skip"]
-- >   == ["packages/*", "!packages/skip"]
rebaseSetting :: Path Abs Dir -> Path Abs Dir -> Key -> Value -> Value
rebaseSetting fromDir toDir name value = case name of
  "packages" -> eachString (rebaseGlob (location fromDir) (location toDir)) value
  _ -> value

rewrite :: (Text -> Maybe Text) -> Value -> Value
rewrite rebase value = case value of
  String text -> maybe value String (rebase text)
  _ -> value

eachString :: (Text -> Maybe Text) -> Value -> Value
eachString rebase value = case value of
  Array items -> Array (fmap (rewrite rebase) items)
  _ -> rewrite rebase value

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

-- | pnpm's @rebase::rebase_path@: 'Nothing' for a path that does not move
-- with its file (absolute, under the home directory, or starting with an
-- environment variable), or across drives. A leading @./@ is kept.
rebasePath :: Location -> Location -> Text -> Maybe Text
rebasePath (Location fromDrive from) (Location toDrive to) value = do
  guard $ movesWithItsFile value && fromDrive == toDrive
  let relative = relativeSegments to . normalizeSegments $ from <> Text.splitOn "/" (Text.replace "\\" "/" value)
  pure $
    if Text.null relative
      then "."
      else
        if ("./" `Text.isPrefixOf` value || ".\\" `Text.isPrefixOf` value) && not ("." `Text.isPrefixOf` relative)
          then "./" <> relative
          else relative
  where
    movesWithItsFile = isJust . parseMaybe (notFollowedBy fixedPathStart *> takeWhile1P Nothing (const True))

-- | The start of a path that @rebase::moves_with_its_file@ leaves in place:
-- absolute (@/@, @\\@ or a drive such as @C:@), under the home directory
-- (@~@), or starting with an environment variable (@$@).
fixedPathStart :: Parser ()
fixedPathStart = void (oneOf ("/\\~$" :: String)) <|> void (satisfy (\c -> isAsciiUpper c || isAsciiLower c) *> char ':')

-- | pnpm's @rebase::rebase_glob@: a negated glob keeps its @!@.
rebaseGlob :: Location -> Location -> Text -> Maybe Text
rebaseGlob from to glob = case Text.uncons glob of
  Just ('!', negated) -> ("!" <>) <$> rebasePath from to negated
  _ -> rebasePath from to glob
