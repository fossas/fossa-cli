{-# LANGUAGE GADTs #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

module Reachability.GradleSpec (spec) where

import App.Fossa.Config.Analyze (StrategyConfig (..), UseGitBackedCargoLocators (UseGitBackedCargoLocators))
import App.Fossa.Reachability.Gradle (
  gradleJarCallGraph,
  jarFileSignifier,
  jarPathsFromScriptOutput,
 )
import Control.Algebra (Algebra)
import Control.Carrier.Diagnostics (runDiagnostics)
import Control.Carrier.Reader (runReader)
import Control.Carrier.Simple (interpretState)
import Control.Carrier.Stack (runStack)
import Control.Carrier.State.Strict (StateC, modify)
import Data.ByteString.Lazy.Char8 qualified as BLC
import Data.Set qualified as Set
import Data.String.Conversion (ConvertUtf8 (..), toText)
import Data.Text (Text)
import Data.Text qualified as Text
import Effect.Exec (CmdSuccess (..), Command (..), ExecF (..))
import Effect.Logger (ignoreLogger)
import Effect.ReadFS (runReadFSIO)
import Path (Abs, File, Path, mkRelFile, toFilePath, (</>))
import Path.IO qualified as PIO
import Test.Effect (it', shouldBe')
import Test.Hspec (Spec, describe, it, runIO, shouldBe)
import Text.RawString.QQ (r)

spec :: Spec
spec = describe "Gradle" $ do
  jarPathsFromScriptOutputSpec
  gradleJarCallGraphSpec

gradleJarCallGraphSpec :: Spec
gradleJarCallGraphSpec = describe "gradleJarCallGraph" $ do
  it "requests :jarPaths for the root project when gradleIncludeRootProject is set" $ do
    targets <- jarPathTargets True
    targets `shouldBe` [":api:jarPaths", ":jarPaths", ":lib:jarPaths"]

  it "does not request :jarPaths for the root project by default" $ do
    targets <- jarPathTargets False
    targets `shouldBe` [":api:jarPaths", ":lib:jarPaths"]

-- | Run Gradle reachability discovery against a fake two-subproject build and
-- return the sorted @:jarPaths@ targets it asked Gradle to run.
jarPathTargets :: Bool -> IO [Text]
jarPathTargets includeRoot = PIO.withSystemTempDir "fossa-gradle-spec" $ \dir -> do
  writeFile (toFilePath (dir </> $(mkRelFile "build.gradle"))) ""
  (cmds, _) <-
    runStack
      . ignoreLogger
      . interpretState [] recordGradle
      . runDiagnostics
      . runReadFSIO
      . runReader (strategyConfig includeRoot)
      $ gradleJarCallGraph dir
  pure . Set.toAscList . Set.fromList $ [t | c <- cmds, "-I" `elem` cmdArgs c, t <- cmdArgs c, ":jarPaths" `Text.isSuffixOf` t]

strategyConfig :: Bool -> StrategyConfig
strategyConfig includeRoot =
  StrategyConfig
    { allowedGradleConfigs = Nothing
    , resolvePathDependencies = False
    , useGitBackedCargoLocators = UseGitBackedCargoLocators True
    , enableGoBinaryAnalysis = False
    , gradleIncludeRootProject = includeRoot
    }

recordGradle :: Algebra sig m => ExecF a -> StateC [Command] m a
recordGradle (Exec _ cmd _) = do
  modify (cmd :)
  let out =
        if cmdArgs cmd == ["projects"]
          then BLC.unlines ["Root project 'app'", "+--- Project ':api'", "\\--- Project ':lib'"]
          else ""
  pure (Right (CmdSuccess out ""))

jarPathsFromScriptOutputSpec :: Spec
jarPathsFromScriptOutputSpec = describe "jarPathsFromScriptOutput" $ do
  jarPath <- runIO sampleJar
  it' "should get zero paths from empty" $ do
    paths <- jarPathsFromScriptOutput . encodeUtf8 $ empty
    paths `shouldBe'` []

  it' "should get zero paths when missing jars" $ do
    paths <- jarPathsFromScriptOutput . encodeUtf8 $ noJars
    paths `shouldBe'` []

  it' "should not include path which do not exist" $ do
    paths <- jarPathsFromScriptOutput . encodeUtf8 $ validButMissingPath
    paths `shouldBe'` []

  it' "should get path from successful output" $ do
    paths <- jarPathsFromScriptOutput . encodeUtf8 . toValidEntry $ jarPath
    paths `shouldBe'` [jarPath]

empty :: Text
empty = [r||]

noJars :: Text
noJars =
  [r|
> Task :app:jarPaths
  project is project ':app'
  hasJavaPlugin is true
  runTask is task ':app:jar'

  BUILD SUCCESSFUL in 255ms
  1 actionable task: 1 executed
|]

validButMissingPath :: Text
validButMissingPath =
  [r|
  > Task :app:jarPaths
  project is project ':app'
  hasJavaPlugin is true
  runTask is task ':app:jar'
  JARFILE::/Users/dev/code/example-projects/reachability/java/vulnerable-function-used/app/build/libs/app.jar

  BUILD SUCCESSFUL in 255ms
  1 actionable task: 1 executed
|]

sampleJar :: IO (Path Abs File)
sampleJar = do
  cwd <- PIO.getCurrentDir
  pure (cwd </> $(mkRelFile "test/Reachability/testdata/sample.jar"))

toValidEntry :: Path Abs File -> Text
toValidEntry p = jarFileSignifier <> toText p
