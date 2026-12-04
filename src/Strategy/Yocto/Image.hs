-- | The files a Yocto build writes for each image, which say what the image
-- installs.
--
-- * @tmp/deploy/images/<machine>/<image>.manifest@ lists the installed
--   packages, one @<package> <arch> <version>@ line each.
-- * @tmp/pkgdata/<machine>/runtime-reverse/<package>@ names the recipe that
--   built a package, with the recipe's @PV@ and @PKGV@, and the packages it
--   depends on.
-- * @tmp/pkgdata/<machine>/runtime-rprovides/<name>/@ holds a file named
--   after each package that provides @<name>@.
-- * @<image>.testdata.json@, beside the manifest, holds the image's BitBake
--   variables, including the release series.
module Strategy.Yocto.Image (
  RecipeInfo (..),
  PackageInfo (..),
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

-- | An installed package, as its pkgdata describes it.
data PackageInfo = PackageInfo
  { packageName :: Text
  -- ^ The name the recipe gave the package, which other packages' dependencies
  -- use. An image installs it under a new name when Debian-style renaming
  -- applies: the @zlib@ package is installed as @libz1@.
  , packageRecipe :: RecipeInfo
  , packageDependencies :: [Text]
  -- ^ The names in @RDEPENDS@ and @RRECOMMENDS@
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

-- | The @runtime-reverse@ pkgdata file of the package an image installs as
-- @installed@. Its fields are @<VAR>: <value>@ lines. When the package
-- overrides a field, BitBake writes @<VAR>:<package>: <value>@ instead, never
-- both, naming the package before any rename: the file for @libz1@ has
-- @PKG:zlib: libz1@.
--
-- A package's own @PKGV@ is not its recipe's version (lvm2 gives
-- @libdevmapper@ device-mapper's), so the recipe's @PV@ stands in for it.
parsePkgdata :: Text -> Text -> Maybe PackageInfo
parsePkgdata installed contents = do
  recipe <-
    RecipeInfo
      <$> field "PN"
      <*> field "PV"
      <*> (Map.lookup "PKGV" fields <|> field "PV")
  pure $
    PackageInfo
      { packageName = maybe installed fst (perPackage "PKG")
      , packageRecipe = recipe
      , packageDependencies = foldMap dependencyNames (field "RDEPENDS") <> foldMap dependencyNames (field "RRECOMMENDS")
      }
  where
    fields = Map.fromList . mapMaybe (splitField . Text.stripEnd) $ Text.lines contents
    splitField line = case Text.breakOn ": " line of
      (name, rest) -> (name,) <$> Text.stripPrefix ": " rest
    field name = Map.lookup name fields <|> fmap snd (perPackage name)
    -- The package and value of a field the package overrides.
    perPackage name = listToMaybe . mapMaybe (\(key, value) -> (,value) <$> Text.stripPrefix (name <> ":") key) $ Map.toList fields

-- | The names in a dependency list, without their version constraints:
-- @glibc (>= 2.43) zlib@ names @glibc@ and @zlib@.
dependencyNames :: Text -> [Text]
dependencyNames list =
  let (names, constrained) = Text.breakOn "(" list
   in Text.words names
        <> if Text.null constrained
          then []
          else dependencyNames (Text.drop 1 (Text.dropWhile (/= ')') constrained))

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
