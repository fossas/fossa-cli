module Gradle.GradleSpec (
  spec,
) where

import Data.Set qualified as Set
import Data.String (fromString)
import Strategy.Gradle (parseProjects)
import Test.Hspec

-- | Trimmed output of @gradle projects@ for a build with two subprojects.
multiProjectOutput :: String
multiProjectOutput =
  unlines
    [ "Root project 'app'"
    , "+--- Project ':api'"
    , "\\--- Project ':lib'"
    ]

-- | Output of @gradle projects@ for a build with no subprojects.
singleProjectOutput :: String
singleProjectOutput =
  unlines
    [ "Root project 'app'"
    , "No sub-projects"
    ]

spec :: Spec
spec = describe "parseProjects" $ do
  it "makes the root the only target when there are no subprojects" $ do
    parseProjects False (fromString singleProjectOutput) `shouldBe` Set.fromList [""]
    parseProjects True (fromString singleProjectOutput) `shouldBe` Set.fromList [""]

  it "leaves the root out of a multi-project build by default" $
    parseProjects False (fromString multiProjectOutput) `shouldBe` Set.fromList [":api", ":lib"]

  it "adds the root to a multi-project build when include-root-project is set" $
    parseProjects True (fromString multiProjectOutput) `shouldBe` Set.fromList ["", ":api", ":lib"]
