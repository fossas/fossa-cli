{-# LANGUAGE TemplateHaskell #-}

module Srclib.ConverterSpec (
  spec,
) where

import App.Fossa.Analyze.Project (mkResult)
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Map.Strict qualified as Map
import Data.String.Conversion (toText)
import DepTypes (DepType (SkillType), Dependency (..), VerConstraint (CEq), originPathTag)
import Graphing qualified
import Path (Abs, Dir, File, Path, Rel, mkRelDir, mkRelFile, parseAbsDir, toFilePath, (</>))
import Srclib.Converter (projectToSourceUnit)
import Srclib.Types (
  Locator (..),
  OriginPath,
  SourceUnit (..),
  SourceUnitBuild (..),
  SourceUnitDependency (..),
  textToOriginPath,
 )
import System.Directory (getTemporaryDirectory)
import Test.Hspec (Spec, describe, it, runIO, shouldBe)
import Types (DependencyResults (..), DiscoveredProject (..), DiscoveredProjectType (SkillsProjectType), GraphBreadth (Complete))

skill :: Path Abs Dir -> Maybe (Path Rel File) -> Dependency
skill scanRoot origin =
  Dependency
    { dependencyType = SkillType
    , dependencyName = "pdf"
    , dependencyVersion = Just (CEq "0123456789ab")
    , dependencyLocations = []
    , dependencyEnvironments = mempty
    , dependencyTags = maybe mempty (\file -> Map.singleton originPathTag [toText (scanRoot </> file)]) origin
    }

-- Runs the pipeline an upload goes through: 'mkResult', then 'projectToSourceUnit'.
uploadedDependencies :: Path Abs Dir -> [Dependency] -> [SourceUnitDependency]
uploadedDependencies scanRoot deps =
  maybe [] buildDependencies . sourceUnitBuild . projectToSourceUnit False $
    mkResult
      scanRoot
      DiscoveredProject
        { projectType = SkillsProjectType
        , projectBuildTargets = mempty
        , projectPath = scanRoot </> $(mkRelDir ".agents/skills")
        , projectData = ()
        }
      Nothing
      DependencyResults
        { dependencyGraph = Graphing.directs deps
        , dependencyGraphBreadth = Complete
        , dependencyManifestFiles = []
        }

relativeOrigin :: Path Rel File -> OriginPath
relativeOrigin = textToOriginPath . toText . toFilePath

spec :: Spec
spec = do
  scanRoot <- runIO $ (</> $(mkRelDir "converter-spec-scan")) <$> (getTemporaryDirectory >>= parseAbsDir)
  let pdfLocator = Locator "skill" "pdf" (Just "0123456789ab")

  describe "projectToSourceUnit origin paths" $ do
    it "uploads a dependency's tagged files relative to the scan root, merged across nodes that share its locator" $ do
      let deps =
            [ skill scanRoot (Just $(mkRelFile ".agents/skills/pdf/SKILL.md"))
            , skill scanRoot (Just $(mkRelFile ".agents/skills/pdf-copy/SKILL.md"))
            ]
      map (\dep -> (sourceDepLocator dep, sourceDepOriginPaths dep)) (uploadedDependencies scanRoot deps)
        `shouldBe` [
                     ( pdfLocator
                     ,
                       [ relativeOrigin $(mkRelFile ".agents/skills/pdf-copy/SKILL.md")
                       , relativeOrigin $(mkRelFile ".agents/skills/pdf/SKILL.md")
                       ]
                     )
                   ]

    it "leaves a dependency without the tag with no origin paths of its own" $
      map sourceDepOriginPaths (uploadedDependencies scanRoot [skill scanRoot Nothing]) `shouldBe` [[]]

  describe "SourceUnitDependency JSON" $
    it "writes origin_paths only when there are some" $ do
      let keysOf dep = case Aeson.toJSON dep of
            Aeson.Object obj -> KeyMap.keys obj
            _ -> []
          bare = SourceUnitDependency pdfLocator [] Aeson.Null []
      "origin_paths" `elem` keysOf bare `shouldBe` False
      "origin_paths" `elem` keysOf bare{sourceDepOriginPaths = ["a/SKILL.md"]} `shouldBe` True
