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

-- | Output of @gradle projects@ run in the directory of ':services', a project
-- that is not the build's root: Gradle found the settings file in a parent.
nonRootProjectOutput :: String
nonRootProjectOutput =
  unlines
    [ "Project ':services'"
    , "Project hierarchy:"
    , "Project ':services'"
    , "\\--- Project ':services:api'"
    , "Project locations:"
    , "project ':services' - /services"
    , "project ':services:api' - /services/api"
    ]

-- | Output of @gradle projects@ for a multi-project build whose build script
-- prints a line that starts like a project header before Gradle's report.
printingBuildOutput :: String
printingBuildOutput =
  unlines
    [ "Project ':lib' configured"
    , "Root project 'app'"
    , "+--- Project ':api'"
    , "\\--- Project ':lib'"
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

  it "adds the scanned project, not the build's root, when the scanned project is not the root" $
    parseProjects True (fromString nonRootProjectOutput) `shouldBe` Set.fromList [":services", ":services:api"]

  it "adds the root when the build script prints a line starting with \"Project '\" before the report" $
    parseProjects True (fromString printingBuildOutput) `shouldBe` Set.fromList ["", ":api", ":lib"]

  it "leaves a non-root scanned project out by default" $
    parseProjects False (fromString nonRootProjectOutput) `shouldBe` Set.fromList [":services:api"]
