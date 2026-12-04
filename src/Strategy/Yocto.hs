{-# LANGUAGE QuasiQuotes #-}

-- | Yocto builds: the recipes whose packages each image installs.
--
-- A build directory is one with a @conf/bblayers.conf@. After a build, its
-- @tmp@ directory says what each image installs, and the build's layers say
-- which layer each recipe comes from (see "Strategy.Yocto.Layers"). Each
-- recipe is reported as @yocto+<recipe>#<collection>$<series>#<PKGV>@, which
-- FOSSA resolves against its catalog of the public Yocto layers.
--
-- A recipe depends on the recipes whose packages its packages depend on or
-- recommend. The recipes no other recipe needs are direct: what the image was
-- asked to install, itself or through an image feature.
--
-- Package groups (@packagegroup-*@) are not reported. They build nothing: each
-- is a named list of packages to install, so what a group lists takes its
-- place, as direct dependencies when the image installs the group directly.
--
-- Build-time-only recipes (compilers, @-native@ tools) are not reported: they
-- do not ship in an image.
module Strategy.Yocto (
  discoverVisitor,
  findImages,
  mkProject,
  getDeps,
  YoctoProject (..),
  YoctoImage (..),
) where

import App.Fossa.Analyze.Types (AnalyzeProject (analyzeProject, analyzeProjectStaticOnly))
import Control.Effect.Diagnostics (Diagnostics, Has, context, recover, warn)
import Control.Monad (join)
import Data.Aeson (ToJSON)
import Data.Either (fromRight)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, isNothing, mapMaybe)
import Data.Set qualified as Set
import Data.Set.NonEmpty (nonEmpty, toSet)
import Data.String.Conversion (toString, toText)
import Data.Text (Text)
import Data.Text qualified as Text
import DepTypes (
  DepEnvironment (EnvProduction),
  DepType (YoctoType),
  Dependency (..),
  VerConstraint (CEq),
 )
import Discovery.Walk (WalkStep (WalkContinue, WalkSkipAll))
import Effect.ReadFS (ReadFS, doesFileExist, listDir', readContentsJson, readContentsText)
import GHC.Generics (Generic)
import Graphing (Graphing)
import Graphing qualified
import Path (Abs, Dir, File, Path, dirname, filename, parent, parseRelDir, parseRelFile, reldir, relfile, (</>))
import Strategy.Yocto.Image (
  PackageInfo (..),
  RecipeInfo (..),
  TestData (testDataSeries),
  imageNameFromManifest,
  isImageManifest,
  parseManifest,
  parsePkgdata,
  testDataFileName,
 )
import Strategy.Yocto.Layers (RecipeLayers, chooseCollection, readRecipeLayers)
import System.FilePath (dropTrailingPathSeparator)
import Types (
  BuildTarget (BuildTarget),
  DependencyResults (..),
  DiscoveredProject (..),
  DiscoveredProjectType (YoctoProjectType),
  FoundTargets (FoundTargets, ProjectWithoutTargets),
  GraphBreadth (Complete),
 )

-- | A build directory and the images built in it.
data YoctoProject = YoctoProject
  { yoctoBuildDir :: Path Abs Dir
  , yoctoImages :: [YoctoImage]
  }
  deriving (Eq, Ord, Show, Generic)

instance ToJSON YoctoProject

-- | An image built in a build directory. Its name is its build target.
data YoctoImage = YoctoImage
  { imageName :: Text
  , imageManifest :: Path Abs File
  , imagePkgdata :: Path Abs Dir
  -- ^ @tmp/pkgdata/<machine>@ for the image's machine
  }
  deriving (Eq, Ord, Show, Generic)

instance ToJSON YoctoImage

instance AnalyzeProject YoctoProject where
  analyzeProject = getDeps
  analyzeProjectStaticOnly = getDeps

-- | A build directory is reported only once an image has been built in it.
-- Nothing below a build directory is another build, so the walk skips it.
discoverVisitor :: Has ReadFS sig m => Path Abs Dir -> [Path Abs Dir] -> [Path Abs File] -> m ([YoctoProject], WalkStep)
discoverVisitor dir subdirs _ =
  if [reldir|conf|] `notElem` map dirname subdirs
    then pure ([], WalkContinue)
    else do
      isBuildDir <- doesFileExist (dir </> [relfile|conf/bblayers.conf|])
      if isBuildDir
        then do
          images <- findImages subdirs
          pure (if null images then [] else [YoctoProject dir images], WalkSkipAll)
        else pure ([], WalkContinue)

-- | The images built in a build directory, given its subdirectories. The
-- build's output directory is @tmp@, or @tmp-<libc>@ for distros other than
-- Poky.
findImages :: Has ReadFS sig m => [Path Abs Dir] -> m [YoctoImage]
findImages subdirs = concat <$> traverse imagesIn (filter isTmpDir subdirs)
  where
    isTmpDir dir = case toText (dropTrailingPathSeparator (toString (dirname dir))) of
      "tmp" -> True
      name -> "tmp-" `Text.isPrefixOf` name
    imagesIn tmpDir = do
      (machineDirs, _) <- listing (tmpDir </> [reldir|deploy/images|])
      concat <$> traverse (machineImages tmpDir) machineDirs
    machineImages tmpDir machineDir = do
      (_, files) <- listing machineDir
      let pkgdata = tmpDir </> [reldir|pkgdata|] </> dirname machineDir
          image manifest = YoctoImage (imageNameFromManifest (toText (filename manifest))) manifest pkgdata
      pure . map image $ filter (isImageManifest . toText . filename) files
    listing dir = fromRight ([], []) <$> listDir' dir

mkProject :: YoctoProject -> DiscoveredProject YoctoProject
mkProject project =
  DiscoveredProject
    { projectType = YoctoProjectType
    , projectBuildTargets = maybe ProjectWithoutTargets FoundTargets . nonEmpty . Set.fromList $ map (BuildTarget . imageName) (yoctoImages project)
    , projectPath = yoctoBuildDir project
    , projectData = project
    }

getDeps :: (Has ReadFS sig m, Has Diagnostics sig m) => FoundTargets -> YoctoProject -> m DependencyResults
getDeps targets project = context "Yocto" $ do
  let images = selectImages targets (yoctoImages project)
  layers <- readRecipeLayers (yoctoBuildDir project)
  graph <- mconcat <$> traverse (imageGraph layers) images
  pure $
    DependencyResults
      { dependencyGraph = graph
      , dependencyGraphBreadth = Complete
      , dependencyManifestFiles = map imageManifest images
      }

selectImages :: FoundTargets -> [YoctoImage] -> [YoctoImage]
selectImages targets images = case targets of
  ProjectWithoutTargets -> images
  FoundTargets selected -> filter ((`Set.member` toSet selected) . BuildTarget . imageName) images

-- | The recipes of the packages an image installs, and the edges between them.
-- A recipe whose layer is not found is left out with a warning, since its
-- locator would name no recipe, and the edges through it are kept.
imageGraph :: (Has ReadFS sig m, Has Diagnostics sig m) => RecipeLayers -> YoctoImage -> m (Graphing Dependency)
imageGraph layers image = context ("Image " <> imageName image) $ do
  series <- imageSeries image
  installed <- parseManifest <$> readContentsText (imageManifest image)
  found <- traverse (readPackage (imagePkgdata image)) installed
  let packages = catMaybes found
      unread = map fst . filter (isNothing . snd) $ zip installed found
  providers <- providersOf (imagePkgdata image) packages
  let graph = Graphing.shrink (not . isPackageGroup) . withDirects $ recipeGraph packages providers
      recipes = Graphing.vertexList graph
      collections = Map.fromList $ mapMaybe (\recipe -> (recipe,) <$> chooseCollection (recipeName recipe) (recipeVersion recipe) layers) recipes
      unlocated = Set.toList . Set.fromList . map recipeName $ filter (`Map.notMember` collections) recipes
      located recipe = recipeDependency series recipe <$> Map.lookup recipe collections
  warnIfAny "packages with no pkgdata, so their recipes are not reported" unread
  warnIfAny "recipes in no layer of the build, so they are not reported" unlocated
  pure . Graphing.induceJust . Graphing.gmap located $ Graphing.shrink (`Map.member` collections) graph

-- | Recipes, with an edge to each recipe whose installed package one of their
-- packages names in its dependencies. A name no installed package has is
-- looked up among the packages that provide it; one nothing installed
-- provides, such as a recommendation the image left out, adds no edge.
recipeGraph :: [PackageInfo] -> Map Text [Text] -> Graphing RecipeInfo
recipeGraph packages providers = Graphing.deeps (map packageRecipe packages) <> Graphing.edges (concatMap edgesOf packages)
  where
    byName = Map.fromList $ map (\package -> (packageName package, packageRecipe package)) packages
    recipesOf name = case Map.lookup name byName of
      Just recipe -> [recipe]
      Nothing -> mapMaybe (`Map.lookup` byName) (Map.findWithDefault [] name providers)
    edgesOf package =
      filter (uncurry (/=)) . map (packageRecipe package,) $ concatMap recipesOf (packageDependencies package)

-- | The packages providing each name a package depends on that no installed
-- package has, from @runtime-rprovides@.
providersOf :: Has ReadFS sig m => Path Abs Dir -> [PackageInfo] -> m (Map Text [Text])
providersOf pkgdata packages = Map.fromList <$> traverse (\name -> (name,) <$> providers name) unknown
  where
    known = Set.fromList (map packageName packages)
    unknown = Set.toList . Set.fromList $ concatMap (filter (`Set.notMember` known) . packageDependencies) packages
    providers name = case parseRelDir (toString name) of
      Nothing -> pure []
      Just dir ->
        map (toText . filename) . snd . fromRight ([], [])
          <$> listDir' (pkgdata </> [reldir|runtime-rprovides|] </> dir)

-- | Package groups are named @packagegroup-*@ by convention; @packagegroup.bbclass@
-- does not enforce it, so a few public ones (@xorg-fonts-100dpi@) are missed.
isPackageGroup :: RecipeInfo -> Bool
isPackageGroup = Text.isPrefixOf "packagegroup-" . recipeName

-- | Makes direct the recipes no other recipe needs, then any a cycle keeps
-- from being reached, since FOSSA drops what no direct dependency reaches.
withDirects :: Ord a => Graphing a -> Graphing a
withDirects graph = Graphing.promoteToDirect (`Set.notMember` reached) tops
  where
    tops = Graphing.promoteToDirect (not . Graphing.hasPredecessors graph) graph
    reached = Set.fromList . Graphing.vertexList $ Graphing.pruneUnreachable tops

warnIfAny :: Has Diagnostics sig m => Text -> [Text] -> m ()
warnIfAny message names =
  if null names
    then pure ()
    else warn $ "Yocto: " <> message <> ": " <> Text.intercalate ", " names

-- | The image's release series. Without one, FOSSA picks the newest series
-- offering each recipe's version.
imageSeries :: (Has ReadFS sig m, Has Diagnostics sig m) => YoctoImage -> m (Maybe Text)
imageSeries image = do
  let manifest = imageManifest image
      testData = parseRelFile . toString . testDataFileName . toText $ filename manifest
  case testData of
    Nothing -> pure Nothing
    Just name -> do
      let path = parent manifest </> name
      exists <- doesFileExist path
      if exists
        then join <$> recover (testDataSeries <$> readContentsJson path)
        else do
          warn ("Yocto: no " <> toText name <> ", so recipes are reported without their release series" :: Text)
          pure Nothing

-- | An installed package, from its @runtime-reverse@ pkgdata.
readPackage :: (Has ReadFS sig m, Has Diagnostics sig m) => Path Abs Dir -> Text -> m (Maybe PackageInfo)
readPackage pkgdata package =
  case parseRelFile (toString package) of
    Nothing -> pure Nothing
    Just name -> do
      let path = pkgdata </> [reldir|runtime-reverse|] </> name
      exists <- doesFileExist path
      if exists
        then parsePkgdata package <$> readContentsText path
        else pure Nothing

recipeDependency :: Maybe Text -> RecipeInfo -> Text -> Dependency
recipeDependency series recipe collection =
  Dependency
    { dependencyType = YoctoType
    , dependencyName = recipeName recipe <> "#" <> collection
    , dependencyVersion = Just . CEq $ maybe pkgv (\name -> name <> "#" <> pkgv) series
    , dependencyLocations = []
    , dependencyEnvironments = Set.singleton EnvProduction
    , dependencyTags = Map.empty
    }
  where
    pkgv = recipePackageVersion recipe
