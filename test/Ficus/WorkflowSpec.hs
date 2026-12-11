{-# LANGUAGE CPP #-}
{-# LANGUAGE TemplateHaskell #-}

module Ficus.WorkflowSpec (spec) where

import App.Fossa.Ficus.Types (
  FicusFinding (FicusFinding),
  FicusMessageData (FicusMessageData),
  WorkflowEvent (..),
  WorkflowProgram (..),
  WorkflowTimeouts (WorkflowTimeouts),
  excludedPathsVariable,
  findingToWorkflowEvent,
  workflowExcludedPathsEnv,
  workflowProgramEnv,
  workflowProgramName,
  workflowProgramTimeouts,
  workflowResultJson,
  workflowRunArtifact,
 )
import App.Fossa.Ficus.Workflow (findingsFileName, writeFindingsDoc)
import Control.Exception (throw)
import Data.Aeson qualified as Aeson
import Data.Either (isLeft)
import Data.Map.Strict qualified as Map
import Data.String.Conversion (decodeUtf8)
import Data.Text (Text)
import Data.Text qualified as Text
import Path (Abs, Dir, Path, mkRelDir, parseAbsDir, toFilePath, (</>))
import Path.IO qualified as PIO
import System.Directory (doesFileExist)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn, shouldSatisfy)

-- | The fixtures below are valid paths only on the platform they are written
-- for; a parse failure means the fixture itself is broken, so fail with the
-- parse error rather than carrying it on to an assertion.
mustParse :: (Show e) => (String -> Either e p) -> String -> p
mustParse f s = either (throw . userError . show) id (f s)

targetDir :: Path Abs Dir
workDir :: Path Abs Dir
#ifdef mingw32_HOST_OS
targetDir = mustParse parseAbsDir "C:/repo"
workDir = mustParse parseAbsDir "C:/scratch"
#else
targetDir = mustParse parseAbsDir "/abs/repo"
workDir = mustParse parseAbsDir "/abs/scratch"
#endif

-- | The wire contract with @ficus x-workflow@. Every key name, the schema
-- version and the inferred program are literal here; only the paths are
-- rendered, so the same expectation holds on Windows.
expectedArtifactJson :: Text -> Text -> Text
expectedArtifactJson program extraFields =
  Text.concat
    [ "{\"version\":1"
    , ",\"executable\":{\"program\":\""
    , program
    , "\",\"args\":[]}"
    , ",\"target\":"
    , jsonString targetDir
    , ",\"workingDirectory\":"
    , jsonString workDir
    , extraFields
    , "}"
    ]
  where
    jsonString :: Path Abs t -> Text
    jsonString = decodeUtf8 . Aeson.encode . toFilePath

payloadFinding :: Text -> FicusFinding
payloadFinding = FicusFinding . FicusMessageData "workflow"

spec :: Spec
spec = do
  describe "run artifact encoding" $ do
    it "matches the JSON ficus parses, with ficus's default timeouts" $ do
      let artifact = workflowRunArtifact DependencyUsageAnalyzer targetDir workDir
      Just (Aeson.toJSON artifact) `shouldBe` Aeson.decodeStrictText (expectedArtifactJson "fossa-dependency-usage-analyzer" "")

    it "names the crypto analyzer for the crypto workflow, with its own timeouts" $ do
      let artifact = workflowRunArtifact CryptoAnalyzer targetDir workDir
      Just (Aeson.toJSON artifact)
        `shouldBe` Aeson.decodeStrictText
          (expectedArtifactJson "fossa-crypto-analyzer" ",\"idleTimeoutSeconds\":600,\"totalTimeoutSeconds\":1800")

    it "names the AI analyzer for the AI workflow, with its own timeouts" $ do
      let artifact = workflowRunArtifact AiAnalyzer targetDir workDir
      Just (Aeson.toJSON artifact)
        `shouldBe` Aeson.decodeStrictText
          (expectedArtifactJson "fossa-ai-analyzer" ",\"idleTimeoutSeconds\":600,\"totalTimeoutSeconds\":1800")

  describe "per-program limits" $ do
    it "leaves the dependency-usage analyzer on ficus's defaults and environment" $ do
      workflowProgramTimeouts DependencyUsageAnalyzer `shouldBe` Nothing
      workflowProgramEnv DependencyUsageAnalyzer `shouldBe` mempty

    -- The analyzer's model calls are capped at 300 s each, below the idle
    -- timeout, and it budgets itself to finish inside the total.
    it "gives the crypto analyzer room for model calls and tells it its budget" $ do
      workflowProgramTimeouts CryptoAnalyzer `shouldBe` Just (WorkflowTimeouts 600 1800)
      workflowProgramEnv CryptoAnalyzer `shouldBe` Map.singleton "CRYPTO_USAGE_TIME_BUDGET_SECONDS" "1620"

    -- Like the crypto analyzer, its model calls are capped at 300 s each and it
    -- budgets itself to finish inside the total, in its own variable.
    it "gives the AI analyzer room for model calls and tells it its budget" $ do
      workflowProgramTimeouts AiAnalyzer `shouldBe` Just (WorkflowTimeouts 600 1800)
      workflowProgramEnv AiAnalyzer `shouldBe` Map.singleton "AI_INVENTORY_TIME_BUDGET_SECONDS" "1620"

  describe "excluded paths" $ do
    -- The expectation renders the paths, as the artifact expectations above do,
    -- so it holds on Windows, where they render with backslashes.
    it "tells the analyzer the project's excluded directories, as a JSON array" $ do
      let excluded = [$(mkRelDir "packages/opengrep/rules"), $(mkRelDir "vendor")]
          rendered = decodeUtf8 (Aeson.encode (map toFilePath excluded))
      workflowExcludedPathsEnv excluded `shouldBe` Map.singleton excludedPathsVariable rendered
      rendered `shouldSatisfy` Text.isInfixOf "opengrep"

    it "sets nothing when the project excludes nothing" $
      workflowExcludedPathsEnv [] `shouldBe` mempty

  describe "workflow programs" $ do
    -- ficus accepts exactly these names (WorkflowProgram in
    -- ficus/src/workflow/release.rs) and refuses any other.
    it "spells the release asset names ficus accepts" $
      map workflowProgramName [minBound .. maxBound]
        `shouldBe` ["fossa-dependency-usage-analyzer", "fossa-crypto-analyzer", "fossa-ai-analyzer"]

    it "records each program's result under its own debug-bundle key" $
      map workflowResultJson [minBound .. maxBound]
        `shouldBe` ["workflow.result.json", "workflow.crypto.result.json", "workflow.ai.result.json"]

  describe "findings document" $ do
    it "uses the conventional file name the workflow reads" $
      toFilePath findingsFileName `shouldBe` "project-findings.json"

    it "writes the findings document into the scratch dir" $
      PIO.withSystemTempDir "fossa-workflow-spec" $ \scratchDir -> do
        let doc = Aeson.object ["schemaVersion" Aeson..= (1 :: Int)]
        writeFindingsDoc scratchDir (Just doc)
        let path = scratchDir </> findingsFileName
        exists <- doesFileExist (toFilePath path)
        exists `shouldBe` True
        decoded <- Aeson.eitherDecodeFileStrict' (toFilePath path)
        decoded `shouldBe` Right doc

    it "leaves no file when there are no findings" $
      PIO.withSystemTempDir "fossa-workflow-spec" $ \freshDir -> do
        writeFindingsDoc freshDir Nothing
        doesFileExist (toFilePath (freshDir </> findingsFileName)) `shouldReturn` False

  describe "workflow event decoding" $ do
    it "decodes workflow-started" $
      findingToWorkflowEvent (payloadFinding "{\"type\":\"workflow-started\",\"ficusVersion\":\"1.2.3\",\"executable\":{\"program\":\"node\",\"args\":[]},\"resolvedProgram\":\"/usr/bin/node\",\"analyzerVersion\":\"unknown\"}")
        `shouldBe` Just (Right (WorkflowStarted "/usr/bin/node" "unknown"))

    it "decodes step-completed" $
      findingToWorkflowEvent (payloadFinding "{\"type\":\"step-completed\",\"step\":\"module-discovery\"}")
        `shouldBe` Just (Right (WorkflowStepCompleted "module-discovery"))

    it "decodes workflow-result" $
      findingToWorkflowEvent (payloadFinding "{\"type\":\"workflow-result\",\"result\":{\"schemaVersion\":1,\"packages\":[]}}")
        `shouldBe` Just (Right (WorkflowResult (Aeson.object ["schemaVersion" Aeson..= (1 :: Int), "packages" Aeson..= ([] :: [Aeson.Value])])))

    it "decodes workflow-failed carrying an exitCode" $
      findingToWorkflowEvent (payloadFinding "{\"type\":\"workflow-failed\",\"reason\":\"workflow executable exited with code 3\",\"exitCode\":3,\"stderrTail\":\"boom\"}")
        `shouldBe` Just (Right (WorkflowFailed "workflow executable exited with code 3" "boom"))

    it "decodes workflow-failed carrying a timeout" $
      findingToWorkflowEvent (payloadFinding "{\"type\":\"workflow-failed\",\"reason\":\"workflow executable ran longer than 900 seconds\",\"timeout\":\"total\",\"stderrTail\":\"boom\"}")
        `shouldBe` Just (Right (WorkflowFailed "workflow executable ran longer than 900 seconds" "boom"))

    it "ignores findings from another strategy" $
      findingToWorkflowEvent (FicusFinding (FicusMessageData "vendetta" "{\"type\":\"step-completed\",\"step\":\"module-discovery\"}"))
        `shouldBe` Nothing

    it "keeps the raw payload of a workflow finding it cannot decode" $
      findingToWorkflowEvent (payloadFinding "{\"type\":\"workflow-adjourned\"}")
        `shouldBe` Just (Left "{\"type\":\"workflow-adjourned\"}")

    it "rejects an unrecognised event type rather than decoding it" $
      (Aeson.eitherDecodeStrictText "{\"type\":\"workflow-adjourned\"}" :: Either String WorkflowEvent)
        `shouldSatisfy` isLeft
