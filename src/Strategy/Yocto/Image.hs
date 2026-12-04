-- | The files a Yocto build writes for each image, which say what the image
-- installs.
--
-- * @tmp/deploy/images/<machine>/<image>.manifest@ lists the installed
--   packages, one @<package> <arch> <version>@ line each.
-- * @tmp/pkgdata/<machine>/runtime-reverse/<package>@ names the recipe that
--   built a package, with the recipe's @PV@ and @PKGV@.
-- * @<image>.testdata.json@, beside the manifest, holds the image's BitBake
--   variables, including the release series.
module Strategy.Yocto.Image (
  RecipeInfo (..),
  TestData (..),
  parseManifest,
  parsePkgdata,
  isImageManifest,
  imageNameFromManifest,
  testDataFileName,
) where

import Control.Applicative ((<|>))
import Data.Aeson (FromJSON (parseJSON), withObject, (.:?))
import Data.Char (isDigit)
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text

-- | The recipe that built a package.
data RecipeInfo = RecipeInfo
  { recipeName :: Text
  -- ^ @PN@
  , recipeVersion :: Text
  -- ^ @PV@, which a recipe file's name carries
  , recipePackageVersion :: Text
  -- ^ @PKGV@: @PV@ with a git recipe's commits filled in, as Yocto's catalog
  -- matches it
  }
  deriving (Eq, Ord, Show)

-- | The release series an image was built from: the first name in
-- @LAYERSERIES_CORENAMES@, which lists the release first.
newtype TestData = TestData {testDataSeries :: Maybe Text}
  deriving (Eq, Show)

instance FromJSON TestData where
  parseJSON = withObject "testdata.json" $ \obj ->
    TestData . (>>= listToMaybe . Text.words) <$> obj .:? "LAYERSERIES_CORENAMES"

-- | The installed package names of an image manifest.
parseManifest :: Text -> [Text]
parseManifest = mapMaybe (listToMaybe . Text.words) . Text.lines

-- | The recipe of a @runtime-reverse@ pkgdata file. Its fields are
-- @<VAR>: <value>@ lines. When the package overrides a field, BitBake writes
-- @<VAR>:<package>: <value>@ instead, never both, naming the package before
-- any rename: the file for @libz1@ has @PKGV:zlib@.
--
-- A package's own @PKGV@ is not its recipe's version (lvm2 gives
-- @libdevmapper@ device-mapper's), so the recipe's @PV@ stands in for it.
parsePkgdata :: Text -> Maybe RecipeInfo
parsePkgdata contents =
  RecipeInfo
    <$> field "PN"
    <*> field "PV"
    <*> (Map.lookup "PKGV" fields <|> field "PV")
  where
    fields = Map.fromList . mapMaybe splitField $ Text.lines contents
    splitField line = case Text.breakOn ": " line of
      (name, rest) -> (name,) <$> Text.stripPrefix ": " rest
    field name = Map.lookup name fields <|> perPackage name
    perPackage name = snd <$> find (Text.isPrefixOf (name <> ":") . fst) (Map.toList fields)

-- | Whether a file in an image deploy directory is an image's manifest under
-- its link name. Each build also writes it under a name with the build's
-- 14-digit timestamp, which is skipped so each image is read once.
isImageManifest :: Text -> Bool
isImageManifest name =
  ".manifest" `Text.isSuffixOf` name
    && not (any ((>= 14) . Text.length) (Text.split (not . isDigit) name))

-- | The image a manifest is for, as a build target:
-- @core-image-minimal-qemux86-64.rootfs.manifest@ is
-- @core-image-minimal-qemux86-64@. Releases before 4.3 leave out @.rootfs@.
imageNameFromManifest :: Text -> Text
imageNameFromManifest name = dropSuffix ".rootfs" (dropSuffix ".manifest" name)
  where
    dropSuffix suffix text = fromMaybe text (Text.stripSuffix suffix text)

-- | The @testdata.json@ written beside a manifest.
testDataFileName :: Text -> Text
testDataFileName manifest = fromMaybe manifest (Text.stripSuffix ".manifest" manifest) <> ".testdata.json"
