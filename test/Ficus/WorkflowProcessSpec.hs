{-# LANGUAGE CPP #-}
{-# LANGUAGE TemplateHaskell #-}

module Ficus.WorkflowProcessSpec (spec) where

#ifdef mingw32_HOST_OS
import Test.Hspec (Spec)

-- The fake ficus is a @/bin/sh@ script, which the Windows CI runner does not have.
spec :: Spec
spec = pure ()
#else
import App.Fossa.Ficus.Analyze (execFicusStreaming)
import App.Fossa.Ficus.Types (
  FicusMessage (FicusMessageFinding),
  WorkflowEvent (WorkflowResult, WorkflowStepCompleted),
  WorkflowProgram (AiAnalyzer, CryptoAnalyzer, DependencyUsageAnalyzer),
  findingToWorkflowEvent,
  workflowResultJson,
  workflowRunArtifact,
 )
import App.Fossa.Ficus.Workflow (findingsFileName, runWorkflowWith, workflowCommand)
import Control.Carrier.Debug (Scope (scopeMetadata), runDebug)
import Control.Effect.Exception (SomeException, try)
import Control.Effect.Lift (Has, Lift, sendIO)
import Control.Exception (throw, throwIO)
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as BL
import Data.Either (isLeft, rights)
import Data.Map qualified as Map
import Data.Maybe (mapMaybe)
import Data.String.Conversion (decodeUtf8, toString, toText)
import Data.Text (Text)
import Data.Text qualified as Text
import Effect.Exec (AllowErr (Never), Command (..), ExitCode (ExitFailure, ExitSuccess))
import Path (Abs, Dir, Path, mkRelDir, parseAbsDir, parseRelFile, toFilePath, (</>))
import System.Directory (getPermissions, setOwnerExecutable, setPermissions)
import Test.Effect (expectFatal', itWithTempDir', shouldBe', shouldSatisfy')
import Test.Hspec (Spec, describe)

-- | The fixtures below are valid paths on the platform the tests run on; a
-- parse failure means the fixture itself is broken, so fail with the parse
-- error rather than carrying it on to an assertion.
mustParse :: (Show e) => (String -> Either e p) -> String -> p
mustParse f s = either (throw . userError . show) id (f s)

spec :: Spec
spec = do
  streamingSpec
  workflowSpec

-- | ficus's own wire-contract assertion, rebuilt here so the fake speaks exactly
-- what fossa-cli sees in production (@ficus/tests/it/workflow.rs:308-318@).
observationEnvelope :: Text -> Text
observationEnvelope payload =
  decodeUtf8 . Aeson.encode $
    Aeson.object
      [ "version" Aeson..= (1 :: Int)
      , "level" Aeson..= ("INFO" :: Text)
      , "observation"
          Aeson..= Aeson.object
            [ "kind" Aeson..= ("finding" :: Text)
            , "payload" Aeson..= payload
            , "strategy" Aeson..= ("workflow" :: Text)
            ]
      ]

workflowStartedPayload :: Text
workflowStartedPayload =
  decodeUtf8 . Aeson.encode $
    Aeson.object
      [ "type" Aeson..= ("workflow-started" :: Text)
      , "ficusVersion" Aeson..= ("0.0.0" :: Text)
      , "executable" Aeson..= Aeson.object ["program" Aeson..= ("node" :: Text), "args" Aeson..= ([] :: [Text])]
      , "resolvedProgram" Aeson..= ("/usr/bin/node" :: Text)
      , "analyzerVersion" Aeson..= ("unknown" :: Text)
      ]

stepCompletedPayload :: Text
stepCompletedPayload =
  decodeUtf8 . Aeson.encode $
    Aeson.object ["type" Aeson..= ("step-completed" :: Text), "step" Aeson..= ("module-discovery" :: Text)]

workflowResultPayload :: Text
workflowResultPayload =
  decodeUtf8 . Aeson.encode $
    Aeson.object
      [ "type" Aeson..= ("workflow-result" :: Text)
      , "result" Aeson..= expectedResult
      ]

expectedResult :: Aeson.Value
expectedResult = Aeson.object ["schemaVersion" Aeson..= (1 :: Int)]

-- | A crypto analyzer result: its body is under the top-level @cryptoAnalysis@ key.
expectedCryptoResult :: Aeson.Value
expectedCryptoResult = Aeson.object ["cryptoAnalysis" Aeson..= Aeson.object ["schemaVersion" Aeson..= (1 :: Int)]]

cryptoResultPayload :: Text
cryptoResultPayload =
  decodeUtf8 . Aeson.encode $
    Aeson.object
      [ "type" Aeson..= ("workflow-result" :: Text)
      , "result" Aeson..= expectedCryptoResult
      ]

-- | An AI analyzer result: its body is under the top-level @aiInventory@ key.
expectedAiResult :: Aeson.Value
expectedAiResult = Aeson.object ["aiInventory" Aeson..= Aeson.object ["schemaVersion" Aeson..= (1 :: Int)]]

aiResultPayload :: Text
aiResultPayload =
  decodeUtf8 . Aeson.encode $
    Aeson.object
      [ "type" Aeson..= ("workflow-result" :: Text)
      , "result" Aeson..= expectedAiResult
      ]

happyPayloads :: [Text]
happyPayloads = [stepCompletedPayload, workflowResultPayload]

-- | A fake ficus: emits the given observations, copies its stdin to stderr so a
-- test can prove the run artifact arrived there, and exits with the given code.
fakeFicus :: [Text] -> Int -> Text
fakeFicus payloads exitCode =
  Text.unlines $
    ["#!/bin/sh"]
      <> map (\payload -> "printf '%s\\n' '" <> observationEnvelope payload <> "'") payloads
      <> ["cat >&2", "exit " <> toText (show exitCode)]

-- | A fake ficus that first asserts a shell test (@guard@) about its own
-- working directory, so a run that reaches its observations proves what the
-- child found on disk.
fakeFicusGuarded :: Text -> [Text] -> Text
fakeFicusGuarded guard payloads =
  Text.unlines $
    ["#!/bin/sh", guard]
      <> map (\payload -> "printf '%s\\n' '" <> observationEnvelope payload <> "'") payloads
      <> ["exit 0"]

-- | The findings-document check, run in the child: the file's text must match
-- byte for byte, and a missing file fails the test (exit 7).
findingsGuard :: Text -> Text
findingsGuard expected =
  Text.concat ["[ \"$(cat ./", toText (toFilePath findingsFileName), ")\" = '", expected, "' ] || exit 7"]

writeFakeFicusScript :: (Has (Lift IO) sig m) => Path Abs Dir -> Text -> m Command
writeFakeFicusScript dir script = do
  let path = dir </> mustParse parseRelFile "fake-ficus.sh"
  sendIO $ do
    writeFile (toFilePath path) (toString script)
    permissions <- getPermissions (toFilePath path)
    setPermissions (toFilePath path) (setOwnerExecutable True permissions)
  pure
    Command
      { cmdName = toText $ toFilePath path
      , cmdArgs = []
      , cmdAllowErr = Never
      , cmdEnvVars = Map.empty
      }

writeFakeFicus :: (Has (Lift IO) sig m) => Path Abs Dir -> [Text] -> Int -> m Command
writeFakeFicus dir payloads exitCode = writeFakeFicusScript dir (fakeFicus payloads exitCode)

runArtifactBytes :: ByteString
runArtifactBytes =
  BL.toStrict . Aeson.encode $
    workflowRunArtifact
      DependencyUsageAnalyzer
      (mustParse parseAbsDir "/abs/repo")
      (mustParse parseAbsDir "/abs/scratch")

collectMessages :: [FicusMessage] -> FicusMessage -> IO [FicusMessage]
collectMessages acc message = pure (acc <> [message])

-- | Fails the stream mid-run, after the first observation has been teed to the
-- debug log but before the run can end normally.
explodingStep :: [FicusMessage] -> FicusMessage -> IO [FicusMessage]
explodingStep _ _ = throwIO $ userError "stream processing exploded"

decodedEvents :: [FicusMessage] -> [WorkflowEvent]
decodedEvents = rights . mapMaybe toEvent
  where
    toEvent (FicusMessageFinding finding) = findingToWorkflowEvent finding
    toEvent _ = Nothing

streamingSpec :: Spec
streamingSpec = describe "execFicusStreaming" $ do
  itWithTempDir' "streams observations, delivers the artifact on stdin, and reports success" $ \tmpDir -> do
    cmd <- writeFakeFicus tmpDir happyPayloads 0
    (messages, exitCode, stdErrLines) <-
      execFicusStreaming tmpDir cmd (Just runArtifactBytes) Nothing "fossa.ficus-workflow" collectMessages []
    decodedEvents messages
      `shouldBe'` [WorkflowStepCompleted "module-discovery", WorkflowResult expectedResult]
    stdErrLines `shouldSatisfy'` any (Text.isInfixOf (decodeUtf8 runArtifactBytes))
    exitCode `shouldBe'` ExitSuccess

  itWithTempDir' "runs ficus with the workflow command's own environment over the inherited one" $ \tmpDir -> do
    -- The guard runs in the spawned process: it sees the crypto budget the
    -- command carries, and still inherits the parent's HOME.
    script <-
      writeFakeFicusScript
        tmpDir
        ( fakeFicusGuarded
            "[ \"$CRYPTO_USAGE_TIME_BUDGET_SECONDS\" = 1620 ] || exit 9; [ -n \"$HOME\" ] || exit 10"
            happyPayloads
        )
    let cmd = workflowCommand CryptoAnalyzer [] (cmdName script)
    (_, exitCode, _) <-
      execFicusStreaming tmpDir cmd (Just runArtifactBytes) Nothing "fossa.ficus-workflow" collectMessages ([] :: [FicusMessage])
    exitCode `shouldBe'` ExitSuccess

  itWithTempDir' "runs ficus with the AI workflow's own budget, not the crypto one" $ \tmpDir -> do
    script <-
      writeFakeFicusScript
        tmpDir
        ( fakeFicusGuarded
            "[ \"$AI_INVENTORY_TIME_BUDGET_SECONDS\" = 1620 ] || exit 9; [ -z \"$CRYPTO_USAGE_TIME_BUDGET_SECONDS\" ] || exit 11; [ -n \"$HOME\" ] || exit 10"
            happyPayloads
        )
    let cmd = workflowCommand AiAnalyzer [] (cmdName script)
    (_, exitCode, _) <-
      execFicusStreaming tmpDir cmd (Just runArtifactBytes) Nothing "fossa.ficus-workflow" collectMessages ([] :: [FicusMessage])
    exitCode `shouldBe'` ExitSuccess

  itWithTempDir' "runs ficus with the project's excluded directories beside the crypto budget" $ \tmpDir -> do
    script <-
      writeFakeFicusScript
        tmpDir
        ( fakeFicusGuarded
            "[ \"$FOSSA_ANALYZER_EXCLUDED_PATHS\" = '[\"rules/\"]' ] || exit 9; [ \"$CRYPTO_USAGE_TIME_BUDGET_SECONDS\" = 1620 ] || exit 11"
            happyPayloads
        )
    let cmd = workflowCommand CryptoAnalyzer [$(mkRelDir "rules")] (cmdName script)
    (_, exitCode, _) <-
      execFicusStreaming tmpDir cmd (Just runArtifactBytes) Nothing "fossa.ficus-workflow" collectMessages ([] :: [FicusMessage])
    exitCode `shouldBe'` ExitSuccess

  itWithTempDir' "leaves the environment alone for a workflow that sets none" $ \tmpDir -> do
    script <-
      writeFakeFicusScript
        tmpDir
        (fakeFicusGuarded "[ -z \"$CRYPTO_USAGE_TIME_BUDGET_SECONDS\" ] || exit 9; [ -n \"$HOME\" ] || exit 10" happyPayloads)
    let cmd = workflowCommand DependencyUsageAnalyzer [] (cmdName script)
    (_, exitCode, _) <-
      execFicusStreaming tmpDir cmd (Just runArtifactBytes) Nothing "fossa.ficus-workflow" collectMessages ([] :: [FicusMessage])
    exitCode `shouldBe'` ExitSuccess

  itWithTempDir' "reports a non-zero exit rather than swallowing it" $ \tmpDir -> do
    cmd <- writeFakeFicus tmpDir happyPayloads 3
    (_, exitCode, _) <-
      execFicusStreaming tmpDir cmd (Just runArtifactBytes) Nothing "fossa.ficus-workflow" collectMessages ([] :: [FicusMessage])
    exitCode `shouldBe'` ExitFailure 3

  itWithTempDir' "writes debug logs under the basename it was given" $ \tmpDir -> do
    cmd <- writeFakeFicus tmpDir happyPayloads 0
    _ <-
      execFicusStreaming tmpDir cmd (Just runArtifactBytes) (Just $ toFilePath tmpDir) "fossa.ficus-workflow" collectMessages ([] :: [FicusMessage])
    stdoutLog <- sendIO . readFile . toFilePath $ tmpDir </> mustParse parseRelFile "fossa.ficus-workflow-stdout.log"
    stderrLog <- sendIO . readFile . toFilePath $ tmpDir </> mustParse parseRelFile "fossa.ficus-workflow-stderr.log"
    toText stdoutLog `shouldSatisfy'` Text.isInfixOf (observationEnvelope stepCompletedPayload)
    toText stderrLog `shouldSatisfy'` Text.isInfixOf (decodeUtf8 runArtifactBytes)

  itWithTempDir' "closes the debug logs when stream processing throws" $ \tmpDir -> do
    cmd <- writeFakeFicus tmpDir happyPayloads 0
    outcome <-
      try $
        execFicusStreaming tmpDir cmd (Just runArtifactBytes) (Just $ toFilePath tmpDir) "fossa.ficus-throwing" explodingStep ([] :: [FicusMessage])
    (outcome :: Either SomeException ([FicusMessage], ExitCode, [Text])) `shouldSatisfy'` isLeft
    stdoutLog <- sendIO . readFile . toFilePath $ tmpDir </> mustParse parseRelFile "fossa.ficus-throwing-stdout.log"
    toText stdoutLog `shouldSatisfy'` Text.isInfixOf (observationEnvelope stepCompletedPayload)

workflowSpec :: Spec
workflowSpec = describe "analyzeWithWorkflow" $ do
  itWithTempDir' "fails when ficus exits non-zero" $ \tmpDir -> do
    cmd <- writeFakeFicus tmpDir [stepCompletedPayload] 1
    expectFatal' $ runWorkflowWith DependencyUsageAnalyzer cmd tmpDir Nothing Nothing

  itWithTempDir' "fails when ficus exits cleanly without a result" $ \tmpDir -> do
    cmd <- writeFakeFicus tmpDir [stepCompletedPayload] 0
    expectFatal' $ runWorkflowWith DependencyUsageAnalyzer cmd tmpDir Nothing Nothing

  itWithTempDir' "returns the result and records it in the debug bundle on success" $ \tmpDir -> do
    cmd <- writeFakeFicus tmpDir [workflowStartedPayload, stepCompletedPayload, workflowResultPayload] 0
    (scope, result) <- runDebug $ runWorkflowWith DependencyUsageAnalyzer cmd tmpDir Nothing Nothing
    result `shouldBe'` expectedResult
    Map.lookup (workflowResultJson DependencyUsageAnalyzer) (scopeMetadata scope) `shouldBe'` Just expectedResult

  -- Both analyzers can run in one 'fossa analyze', so each result lands under
  -- its own debug key and neither overwrites the other.
  itWithTempDir' "records the crypto result under its own debug key" $ \tmpDir -> do
    cmd <- writeFakeFicus tmpDir [workflowStartedPayload, stepCompletedPayload, cryptoResultPayload] 0
    (scope, result) <- runDebug $ runWorkflowWith CryptoAnalyzer cmd tmpDir Nothing Nothing
    result `shouldBe'` expectedCryptoResult
    Map.lookup (workflowResultJson CryptoAnalyzer) (scopeMetadata scope) `shouldBe'` Just expectedCryptoResult
    Map.lookup (workflowResultJson DependencyUsageAnalyzer) (scopeMetadata scope) `shouldBe'` Nothing

  -- An embedded ficus older than program selection runs the dependency-usage
  -- analyzer whatever it is asked; that result must not go up as the crypto row,
  -- nor a crypto result as the dependency-usage row.
  itWithTempDir' "fails when the crypto run returns a dependency-usage result" $ \tmpDir -> do
    cmd <- writeFakeFicus tmpDir [workflowStartedPayload, workflowResultPayload] 0
    expectFatal' $ runWorkflowWith CryptoAnalyzer cmd tmpDir Nothing Nothing

  itWithTempDir' "fails when the dependency-usage run returns a crypto result" $ \tmpDir -> do
    cmd <- writeFakeFicus tmpDir [workflowStartedPayload, cryptoResultPayload] 0
    expectFatal' $ runWorkflowWith DependencyUsageAnalyzer cmd tmpDir Nothing Nothing

  itWithTempDir' "records the AI result under its own debug key" $ \tmpDir -> do
    cmd <- writeFakeFicus tmpDir [workflowStartedPayload, aiResultPayload] 0
    (scope, result) <- runDebug $ runWorkflowWith AiAnalyzer cmd tmpDir Nothing Nothing
    result `shouldBe'` expectedAiResult
    Map.lookup (workflowResultJson AiAnalyzer) (scopeMetadata scope) `shouldBe'` Just expectedAiResult
    Map.lookup (workflowResultJson CryptoAnalyzer) (scopeMetadata scope) `shouldBe'` Nothing

  itWithTempDir' "fails when the AI run returns another analyzer's result" $ \tmpDir -> do
    cmd <- writeFakeFicus tmpDir [workflowStartedPayload, cryptoResultPayload] 0
    expectFatal' $ runWorkflowWith AiAnalyzer cmd tmpDir Nothing Nothing

  itWithTempDir' "fails when the dependency-usage run returns an AI result" $ \tmpDir -> do
    cmd <- writeFakeFicus tmpDir [workflowStartedPayload, aiResultPayload] 0
    expectFatal' $ runWorkflowWith DependencyUsageAnalyzer cmd tmpDir Nothing Nothing

  itWithTempDir' "writes the crypto run's debug logs under their own basename" $ \tmpDir -> do
    cmd <- writeFakeFicus tmpDir [workflowStartedPayload, cryptoResultPayload] 0
    _ <- runDebug $ runWorkflowWith CryptoAnalyzer cmd tmpDir (Just $ toFilePath tmpDir) Nothing
    stdoutLog <- sendIO . readFile . toFilePath $ tmpDir </> mustParse parseRelFile "fossa.ficus-crypto-workflow-stdout.log"
    toText stdoutLog `shouldSatisfy'` Text.isInfixOf (observationEnvelope cryptoResultPayload)

  -- The child's working directory is the scratch dir 'runWorkflowWith' creates,
  -- not @tmpDir@ where the script lives, so this guard fails (exit 7) unless
  -- the rendered document was written there before the child started.
  itWithTempDir' "writes the findings document into the run's scratch dir the child reads" $ \tmpDir -> do
    let doc = Aeson.object ["schemaVersion" Aeson..= (1 :: Int), "findings" Aeson..= ([] :: [Aeson.Value])]
    cmd <- writeFakeFicusScript tmpDir (fakeFicusGuarded (findingsGuard (decodeUtf8 $ Aeson.encode doc)) [workflowResultPayload])
    (_, result) <- runDebug $ runWorkflowWith DependencyUsageAnalyzer cmd tmpDir Nothing (Just doc)
    result `shouldBe'` expectedResult
#endif
