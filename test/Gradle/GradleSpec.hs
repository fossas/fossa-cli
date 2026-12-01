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

-- | Output of @gradle projects@ for a non-root project with a description,
-- which Gradle prints after the project path.
describedNonRootProjectOutput :: String
describedNonRootProjectOutput =
  unlines
    [ "Project ':services' - The services"
    , "\\--- Project ':services:api'"
    ]

-- | Output of @gradle projects@ for a root build whose build script prints a
-- line with no closing quote before Gradle's report.
unterminatedLineOutput :: String
unterminatedLineOutput =
  unlines
    [ "Project ':lib"
    , "Root project 'app'"
    , "+--- Project ':api'"
    , "\\--- Project ':lib'"
    ]

-- | Output where a valid non-root header follows the root header. The root
-- header comes first, so the scanned project is the build's root.
rootThenNonRootHeaderOutput :: String
rootThenNonRootHeaderOutput =
  unlines
    [ "Root project 'app'"
    , "Project ':other'"
    , "\\--- Project ':lib'"
    ]

spec :: Spec
spec = describe "parseProjects" $ do
  it "makes the root the only target when there are no subprojects" $
    parseProjects (fromString singleProjectOutput) `shouldBe` Set.fromList [""]

  it "adds the root to a multi-project build" $
    parseProjects (fromString multiProjectOutput) `shouldBe` Set.fromList ["", ":api", ":lib"]

  it "adds the scanned project, not the build's root, when the scanned project is not the root" $
    parseProjects (fromString nonRootProjectOutput) `shouldBe` Set.fromList [":services", ":services:api"]

  it "adds the root when the build script prints a line starting with \"Project '\" before the report" $
    parseProjects (fromString printingBuildOutput) `shouldBe` Set.fromList ["", ":api", ":lib"]

  it "reads the scanned project from a header that has a description" $
    parseProjects (fromString describedNonRootProjectOutput) `shouldBe` Set.fromList [":services", ":services:api"]

  it "ignores a line with no closing quote before the report" $
    parseProjects (fromString unterminatedLineOutput) `shouldBe` Set.fromList ["", ":api", ":lib"]

  it "uses the root header when a non-root header comes after it" $
    parseProjects (fromString rootThenNonRootHeaderOutput) `shouldBe` Set.fromList ["", ":lib"]
