{-# LANGUAGE QuasiQuotes #-}

module Yocto.YoctoSpec (
  spec,
) where

import Data.Aeson (eitherDecode)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import DepTypes (
  DepEnvironment (EnvProduction),
  DepType (YoctoType),
  Dependency (..),
  VerConstraint (CEq),
 )
import Discovery.Walk (walkWithFilters')
import GraphUtil (expectDeps', expectDirect', expectEdges')
import Path (reldir)
import Path.IO (makeAbsolute)
import Strategy.Yocto (discoverVisitor, getDeps)
import Strategy.Yocto.BitbakeConf (Assignment (..), parseAssignments, valuesOf)
import Strategy.Yocto.Image (TestData (..), imageNameFromManifest, isImageManifest)
import Strategy.Yocto.Layers (
  LayerRecipe (..),
  RecipeLayers (..),
  chooseCollection,
  recipeFileNameVersion,
  recipePatterns,
 )
import Test.Effect (expectationFailure', it')
import Test.Hspec (Spec, describe, it, shouldBe)
import Types (DependencyResults (..), FoundTargets (ProjectWithoutTargets))

recipe :: Text -> Text -> Dependency
recipe name version =
  Dependency
    { dependencyType = YoctoType
    , dependencyName = name
    , dependencyVersion = Just (CEq version)
    , dependencyLocations = []
    , dependencyEnvironments = Set.singleton EnvProduction
    , dependencyTags = Map.empty
    }

spec :: Spec
spec = do
  bitbakeConfSpec
  imageSpec
  layersSpec
  strategySpec

bitbakeConfSpec :: Spec
bitbakeConfSpec = describe "BitBake configuration" $ do
  it "joins continued lines and reads each operator" $ do
    let conf =
          "# a comment\n\
          \BBLAYERS ?= \" \\\n\
          \  /layers/meta \\\n\
          \  /layers/meta-oe \\\n\
          \  \"\n\
          \export BBPATH = \"${TOPDIR}\"\n\
          \BBFILE_PATTERN_openembedded-layer := \"^${LAYERDIR}/\"\n\
          \BBFILE_PRIORITY_core='5'\n\
          \include conf/site.conf\n"
    map (\a -> (assignmentName a, Text.words (assignmentValue a))) (parseAssignments conf)
      `shouldBe` [ ("BBLAYERS", ["/layers/meta", "/layers/meta-oe"])
                 , ("BBPATH", ["${TOPDIR}"])
                 , ("BBFILE_PATTERN_openembedded-layer", ["^${LAYERDIR}/"])
                 , ("BBFILE_PRIORITY_core", ["5"])
                 ]

  it "collects a variable's values through its append and prepend overrides" $ do
    let conf = parseAssignments "A = \"1\"\nA:append = \" 2\"\nA_prepend = \"0 \"\nA:remove = \"1\"\nAB = \"3\"\n"
    valuesOf "A" conf `shouldBe` ["1", " 2", "0 "]

imageSpec :: Spec
imageSpec = describe "image files" $ do
  it "reads an image manifest under its link name only" $ do
    isImageManifest "core-image-minimal-qemux86-64.rootfs.manifest" `shouldBe` True
    isImageManifest "core-image-minimal-qemux86-64.manifest" `shouldBe` True
    isImageManifest "core-image-minimal-qemux86-64.rootfs-20261121003512.manifest" `shouldBe` False
    isImageManifest "core-image-minimal-qemux86-64-20200101120000.rootfs.manifest" `shouldBe` False
    isImageManifest "core-image-minimal-qemux86-64.rootfs.testdata.json" `shouldBe` False

  it "names an image after a manifest from before Yocto 4.3" $
    imageNameFromManifest "core-image-sato-qemux86-64.manifest" `shouldBe` "core-image-sato-qemux86-64"

  it "takes the first series a release names" $ do
    eitherDecode "{\"LAYERSERIES_CORENAMES\": \"nanbield mickledore\"}" `shouldBe` Right (TestData (Just "nanbield"))
    eitherDecode "{\"MACHINE\": \"qemux86-64\"}" `shouldBe` Right (TestData Nothing)

layersSpec :: Spec
layersSpec = describe "layers" $ do
  it "reads a recipe's name and version from its file name" $ do
    recipeFileNameVersion "zlib_1.3.2.bb" `shouldBe` Just ("zlib", Just "1.3.2")
    recipeFileNameVersion "packagegroup-core-boot.bb" `shouldBe` Just ("packagegroup-core-boot", Nothing)
    recipeFileNameVersion "zlib_1.3.2.bbappend" `shouldBe` Nothing

  it "reads recipe patterns from BBFILES and BBFILES_DYNAMIC" $ do
    let conf =
          parseAssignments
            "BBFILES += \"${LAYERDIR}/recipes-*/*/*.bb ${LAYERDIR}/recipes-*/*/*.bbappend\"\n\
            \BBFILES_DYNAMIC += \"networking-layer:${LAYERDIR}/dynamic-layers/networking-layer/*/*/*.bb\"\n\
            \BBFILES += \"/elsewhere/*.bb\"\n"
    recipePatterns conf
      `shouldBe` [ ["recipes-*", "*", "*.bb"]
                 , ["dynamic-layers", "networking-layer", "*", "*", "*.bb"]
                 ]

  it "finds no layer for a recipe no layer provides" $ do
    let layers = RecipeLayers $ Map.singleton "zlib" [LayerRecipe "core" 5 (Just "1.3.2")]
    chooseCollection "os-release" "1.0" layers `shouldBe` Nothing

strategySpec :: Spec
strategySpec = describe "strategy" $
  it' "reports each installed recipe once, in the layer that provides it, linked by its packages' dependencies, with package groups replaced by what they list" $ do
    root <- makeAbsolute [reldir|test/Yocto/testdata|]
    projects <- walkWithFilters' discoverVisitor root
    let busybox = recipe "busybox#custom" "wrynose#1.37.0"
        jansson = recipe "jansson#openembedded-layer" "wrynose#2.14"
        linux = recipe "linux-yocto#core" "wrynose#6.18.59+git0+cf1eb35154_0aa9c16e54"
        mdns = recipe "mdns#openembedded-layer" "wrynose#2765.20.4"
        zlib = recipe "zlib#core" "wrynose#1.3.2"
    case projects of
      [project] -> do
        graph <- dependencyGraph <$> getDeps ProjectWithoutTargets project
        expectDeps' [busybox, jansson, linux, mdns, zlib] graph
        expectDirect' [busybox, jansson, linux, mdns] graph
        expectEdges' [(busybox, jansson), (mdns, jansson), (jansson, zlib)] graph
      _ -> expectationFailure' $ "expected one project, found " <> show (length projects)
