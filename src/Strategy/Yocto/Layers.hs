{-# LANGUAGE QuasiQuotes #-}

-- | Which layer provides each recipe of a Yocto build.
--
-- A Yocto locator names a recipe's layer by its collection, the name the
-- layer's @conf/layer.conf@ gives it in @BBFILE_COLLECTIONS@ (@core@ for
-- openembedded-core). A build's outputs only record the layer from Yocto 6.0
-- on, so the layers are read instead: the build's @conf/bblayers.conf@ lists
-- them, and each layer's @BBFILES@ patterns find its recipe files, whose names
-- start with the recipe's name.
module Strategy.Yocto.Layers (
  LayerRecipe (..),
  RecipeLayers (..),
  readRecipeLayers,
  chooseCollection,
  recipeFileNameVersion,
  recipePatterns,
) where

import Control.Effect.Diagnostics (Diagnostics, Has, context, fromMaybeText, recover)
import Data.Bifunctor (second)
import Data.Either (fromRight)
import Data.List.NonEmpty (nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, listToMaybe, mapMaybe)
import Data.Ord (Down (Down))
import Data.String.Conversion (toString, toText)
import Data.Text (Text)
import Data.Text qualified as Text
import Effect.ReadFS (ReadFS, listDir', readContentsText, resolveDir)
import Path (Abs, Dir, File, Path, dirname, filename, relfile, (</>))
import Strategy.Yocto.BitbakeConf (Assignment, parseAssignments, valuesOf)
import System.FilePath (dropTrailingPathSeparator)
import System.FilePattern qualified as FilePattern
import Text.Read (readMaybe)

-- | A recipe file a layer provides.
data LayerRecipe = LayerRecipe
  { layerCollection :: Text
  , layerPriority :: Int
  , layerRecipeVersion :: Maybe Text
  -- ^ The version in the file's name, if it has one: @zlib_1.3.2.bb@ is at
  -- @1.3.2@.
  }
  deriving (Eq, Ord, Show)

-- | The layers providing each recipe name.
newtype RecipeLayers = RecipeLayers (Map Text [LayerRecipe])
  deriving (Eq, Show)

-- | The recipes of each layer the build in @buildDir@ uses. A layer that
-- cannot be read is skipped with a warning; its recipes are then reported as
-- having no layer.
readRecipeLayers ::
  (Has ReadFS sig m, Has Diagnostics sig m) =>
  Path Abs Dir ->
  m RecipeLayers
readRecipeLayers buildDir = context "Reading the build's layers" $ do
  bblayers <- parseAssignments <$> readContentsText (buildDir </> [relfile|conf/bblayers.conf|])
  -- Layers are usually listed by absolute path, sometimes relative to the
  -- build directory through ${TOPDIR}.
  let topDir = toText (dropTrailingPathSeparator (toString buildDir))
      layerPaths = concatMap (Text.words . Text.replace "${TOPDIR}" topDir) (valuesOf "BBLAYERS" bblayers)
  layers <- catMaybes <$> traverse (recover . readLayer buildDir) layerPaths
  pure . RecipeLayers . Map.fromListWith (<>) $ map (second pure) (concat layers)

-- | Each recipe file of the layer at @path@, by recipe name.
readLayer ::
  (Has ReadFS sig m, Has Diagnostics sig m) =>
  Path Abs Dir ->
  Text ->
  m [(Text, LayerRecipe)]
readLayer buildDir path = context ("Reading layer " <> path) $ do
  layerDir <- resolveDir buildDir path
  conf <- parseAssignments <$> readContentsText (layerDir </> [relfile|conf/layer.conf|])
  collection <-
    fromMaybeText "conf/layer.conf sets no BBFILE_COLLECTIONS"
      . listToMaybe
      $ concatMap Text.words (valuesOf "BBFILE_COLLECTIONS" conf)
  files <- concat <$> traverse (expandPattern layerDir) (recipePatterns conf)
  let priority = layerFilePriority collection conf
      toRecipe file = do
        (name, version) <- recipeFileNameVersion (toText (filename file))
        pure (name, LayerRecipe collection priority version)
  pure $ mapMaybe toRecipe files

-- | @BBFILE_PRIORITY_<collection>@, or 0 when unset, as BitBake defaults it.
layerFilePriority :: Text -> [Assignment] -> Int
layerFilePriority collection conf =
  fromMaybe 0 $ readMaybe . toString =<< lastMaybe (valuesOf ("BBFILE_PRIORITY_" <> collection) conf)
  where
    lastMaybe = listToMaybe . reverse

-- | The layer-relative path components of each recipe pattern in @BBFILES@
-- and @BBFILES_DYNAMIC@. Patterns for @.bbappend@ files, and patterns outside
-- @${LAYERDIR}@, are dropped.
--
-- A @BBFILES_DYNAMIC@ entry applies only when another layer is in the build.
-- It is read regardless: a recipe it provides is only looked up when the build
-- built that recipe, which means the entry applied.
recipePatterns :: [Assignment] -> [[Text]]
recipePatterns conf = mapMaybe layerRelative (static <> dynamic)
  where
    static = concatMap Text.words (valuesOf "BBFILES" conf)
    -- Entries are @<collection>:<pattern>@.
    dynamic = map (Text.drop 1 . snd . Text.breakOn ":") $ concatMap Text.words (valuesOf "BBFILES_DYNAMIC" conf)
    layerRelative pat = do
      relative <- Text.stripPrefix "${LAYERDIR}/" pat
      if ".bb" `Text.isSuffixOf` relative && not ("${" `Text.isInfixOf` relative)
        then Just (Text.splitOn "/" relative)
        else Nothing

-- | The files under @dir@ a pattern's path components match. Like BitBake's
-- @glob.glob@, a @*@ matches within one path component.
expandPattern :: Has ReadFS sig m => Path Abs Dir -> [Text] -> m [Path Abs File]
expandPattern dir components = case components of
  [] -> pure []
  [filePattern] -> do
    (_, files) <- listing
    pure $ filter (matchesName filePattern . toText . filename) files
  (dirPattern : rest) -> do
    (dirs, _) <- listing
    concat <$> traverse (`expandPattern` rest) (filter (matchesName dirPattern . dirText) dirs)
  where
    listing = fromRight ([], []) <$> listDir' dir
    dirText = toText . dropTrailingPathSeparator . toString . dirname

matchesName :: Text -> Text -> Bool
matchesName pat name = toString pat FilePattern.?== toString name

-- | The recipe name and version a recipe file's name gives, as BitBake reads
-- them: @<name>_<version>.bb@, or @<name>.bb@ without a version.
recipeFileNameVersion :: Text -> Maybe (Text, Maybe Text)
recipeFileNameVersion file = do
  base <- Text.stripSuffix ".bb" file
  case Text.splitOn "_" base of
    (name : version : _) -> Just (name, Just version)
    [name] -> Just (name, Nothing)
    [] -> Nothing

-- | The collection that provides recipe @name@ at version @pv@. Of several
-- layers providing it, one whose file is at @pv@ is chosen, then the one with
-- the highest @BBFILE_PRIORITY@, which is the one BitBake builds when no
-- version is preferred.
chooseCollection :: Text -> Text -> RecipeLayers -> Maybe Text
chooseCollection name pv (RecipeLayers layers) = do
  candidates <- nonEmpty =<< Map.lookup name layers
  let atVersion = nonEmpty $ NonEmpty.filter ((== Just pv) . layerRecipeVersion) candidates
      preferred = NonEmpty.sortWith (Down . layerPriority) (fromMaybe candidates atVersion)
  pure . layerCollection $ NonEmpty.head preferred
