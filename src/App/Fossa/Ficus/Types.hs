{-# LANGUAGE RecordWildCards #-}

module App.Fossa.Ficus.Types (
  FicusConfig (..),
  FicusMessage (..),
  FicusMessages (..),
  FicusMessageData (..),
  FicusFinding (..),
  FicusDebug (..),
  FicusError (..),
  FicusAnalysisFlag (..),
  FicusStrategy (..),
  FicusAllFlag (..),
  FicusWalkFlag (..),
  FicusNoopFlag (..),
  FicusHashFlag (..),
  FicusSnippetScanFlag,
  FicusSnippetScanResults (..),
  FicusScanStats (..),
  FicusVendettaFlag,
  FicusPerStrategyFlag (..),
  FicusAnalysisResults (..),
  FicusVendoredDependency (..),
  FicusVendoredLocation (..),
  ficusVendoredLocationPath,
  FicusVendoredDependencyScanResults (..),
  WorkflowExecutable (..),
  WorkflowRunArtifact (..),
  WorkflowTimeouts (..),
  WorkflowEvent (..),
  WorkflowProgram (..),
  downloadedWorkflowExecutable,
  workflowRunArtifact,
  workflowProgramTimeouts,
  workflowProgramEnv,
  excludedPathsVariable,
  workflowExcludedPathsEnv,
  findingToWorkflowEvent,
  workflowProgramName,
  workflowResultJson,
  resultMatchesProgram,
) where

import App.Types (ProjectRevision)
import Data.Aeson (FromJSON (parseJSON), ToJSON (toJSON), Value (Object), decodeStrictText, encode, object, withObject, withText, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser, (.:), (.:?))
import Data.ByteString.Lazy qualified as BL
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.String.Conversion (decodeUtf8, toString, toText)
import Data.Text (Text)
import Data.Text qualified as Text
import Fossa.API.Types
import GHC.Generics (Generic)
import Path (Abs, Dir, Path, Rel, toFilePath)
import Srclib.Types (SourceUnit)
import Text.URI
import Types (GlobFilter)

data FicusAnalysisResults = FicusAnalysisResults
  { snippetScanResults :: Maybe FicusSnippetScanResults
  , vendoredDependencyScanResults :: Maybe FicusVendoredDependencyScanResults
  }

newtype FicusVendoredDependencyScanResults = FicusVendoredDependencyScanResults (Maybe SourceUnit)

data FicusVendoredDependency = FicusVendoredDependency
  { ficusVendoredDependencyName :: Text
  , ficusVendoredDependencyEcosystem :: Text
  , ficusVendoredDependencyVersion :: Maybe Text
  , ficusVendoredDependencyLocations :: [FicusVendoredLocation]
  }
  deriving (Eq, Ord, Show, Generic)

instance FromJSON FicusVendoredDependency where
  parseJSON = withObject "FicusVendoredDependency" $ \obj ->
    FicusVendoredDependency
      <$> obj .: "name"
      <*> obj .: "ecosystem"
      <*> obj .:? "version"
      <*> obj .: "locations"

data FicusVendoredLocation
  = FicusVendoredFile Text
  | FicusVendoredDirectory Text
  deriving (Eq, Ord, Show, Generic)

ficusVendoredLocationPath :: FicusVendoredLocation -> Text
ficusVendoredLocationPath (FicusVendoredFile path) = path
ficusVendoredLocationPath (FicusVendoredDirectory path) = path

instance FromJSON FicusVendoredLocation where
  parseJSON = withObject "FicusVendoredLocation" $ \obj -> do
    mFile <- obj .:? "file"
    mDir <- obj .:? "directory"
    case (mFile, mDir) of
      (Just path, Nothing) -> pure $ FicusVendoredFile path
      (Nothing, Just path) -> pure $ FicusVendoredDirectory path
      (Just _, Just _) -> fail "FicusVendoredLocation: both 'file' and 'directory' keys present"
      (Nothing, Nothing) -> fail "FicusVendoredLocation: expected 'file' or 'directory' key"

data FicusSnippetScanResults = FicusSnippetScanResults
  { ficusSnippetScanResultsAnalysisId :: Int
  , ficusSnippetScanResultsBucketId :: Int
  , ficusSnippetScanResultsStats :: FicusScanStats
  }
  deriving (Eq, Ord, Show, Generic)

instance FromJSON FicusSnippetScanResults where
  parseJSON = withObject "FicusSnippetScanResults" $ \obj ->
    FicusSnippetScanResults
      <$> obj .: "analysis_id"
      <*> obj .: "bucket_id"
      <*> obj .: "stats"

data FicusScanStats = FicusScanStats
  { ficusStatsSkippedFiles :: Int
  , ficusStatsProcessedFiles :: Int
  , ficusStatsUniqueProcessedFiles :: Int
  , ficusStatsUniqueNewFiles :: Int
  , ficusStatsUniqueExistingFiles :: Int
  , ficusStatsUniqueMatchedFiles :: Int
  , ficusStatsUniqueUnmatchedFiles :: Int
  , ficusStatsProcessingTimeSeconds :: Double
  }
  deriving (Eq, Ord, Show, Generic)

instance FromJSON FicusScanStats where
  parseJSON = withObject "FicusScanStats" $ \obj ->
    FicusScanStats
      <$> obj .: "skipped_files"
      <*> obj .: "processed_files"
      <*> obj .: "unique_processed_files"
      <*> obj .: "unique_new_files"
      <*> obj .: "unique_existing_files"
      <*> obj .: "unique_matched_files"
      <*> obj .: "unique_unmatched_files"
      <*> obj .: "processing_time_seconds"

data FicusMessages = FicusMessages
  { ficusMessageDebugs :: [FicusDebug]
  , ficusMessageErrors :: [FicusError]
  , ficusMessageFindings :: [FicusFinding]
  }
  deriving (Eq, Ord, Show, Generic)

instance Semigroup FicusMessages where
  FicusMessages w1 e1 m1 <> FicusMessages w2 e2 m2 = FicusMessages (w1 <> w2) (e1 <> e2) (m1 <> m2)

instance Monoid FicusMessages where
  mempty = FicusMessages [] [] []

data FicusMessageData = FicusMessageData
  { ficusMessageDataStrategy :: Text
  , ficusMessageDataPayload :: Text
  }
  deriving (Eq, Ord, Show, Generic)

newtype FicusDebug = FicusDebug FicusMessageData deriving (Eq, Ord, Show, Generic)

newtype FicusFinding = FicusFinding FicusMessageData deriving (Eq, Ord, Show, Generic)

newtype FicusError = FicusError FicusMessageData deriving (Eq, Ord, Show, Generic)

data FicusMessage
  = FicusMessageFinding FicusFinding
  | FicusMessageDebug FicusDebug
  | FicusMessageError FicusError
  deriving (Eq, Ord, Show, Generic)

data FicusMessageKind = FicusMessageKindFinding | FicusMessageKindDebug | FicusMessageKindError
  deriving (Eq, Ord, Show, Generic)

instance FromJSON FicusMessageKind where
  parseJSON = withText "FicusMessageKind" $ \msg -> do
    case msg of
      "finding" -> pure FicusMessageKindFinding
      "error" -> pure FicusMessageKindError
      "debug" -> pure FicusMessageKindDebug
      _ -> fail "invalid Ficus message type"

-- Ficus observations follow the pattern:
-- ```json
-- {
--   "version": 1,
--   "level": "INFO",
--   "observation": {
--     "kind": "finding",
--     "payload": "oiyOd12FYglo6gJu8gnNyytDfZDNGe83yF4rOds7YxU=",
--     "strategy": "hash"
--   }
-- }
--
-- {
--   "version": 1,
--   "level": "DEBUG",
--   "observation": {
--     "kind": "debug",
--     "payload": "A potentially useful but not finding-worthy note",
--     "strategy": "hash"
--   }
-- }
--
-- {
--   "version": 1,
--   "level": "ERROR",
--   "observation": {
--     "kind": "error",
--     "payload": "Something bad happened",
--     "strategy": "hash"
--   }
-- }
-- ```
--
-- Each ficus observation is either:
-- - A finding; at least somewhat likely to be consumed and used by the CLI.
-- - A debug; over-communicative and generally for human eyes.
-- - An error; error messages which ought to be propagated.

instance FromJSON FicusMessage where
  parseJSON (Object o) = do
    observationVersion <- o .: "version" :: Parser Int
    if observationVersion /= 1
      then
        fail "Invalid version for FicusMessage. It must be 1."
      else do
        Object observation <- o .: "observation"
        kind <- observation .: "kind"
        strategy <- observation .: "strategy"
        payload <- observation .: "payload"
        let messageData = FicusMessageData{ficusMessageDataStrategy = strategy, ficusMessageDataPayload = payload}
        case kind of
          FicusMessageKindFinding -> do
            let finding = FicusFinding messageData
            pure $ FicusMessageFinding finding
          FicusMessageKindDebug -> do
            let debug = FicusDebug messageData
            pure $ FicusMessageDebug debug
          FicusMessageKindError -> do
            let ficusError = FicusError messageData
            pure $ FicusMessageError ficusError
  parseJSON _ = fail "Invalid schema for FicusMessage. It must be an object"

data FicusConfig = FicusConfig
  { ficusConfigRootDir :: Path Abs Dir
  , ficusConfigExclude :: [GlobFilter]
  , ficusConfigOnly :: [GlobFilter]
  , ficusConfigEndpoint :: Maybe URI
  , ficusConfigSecret :: Maybe ApiKey
  , ficusConfigRevision :: ProjectRevision -- TODO: get this from `projectRevision AnalyzeConfig`
  , ficusConfigFlags :: [FicusPerStrategyFlag]
  , ficusConfigSnippetScanRetentionDays :: Maybe Int
  , ficusConfigStrategies :: [FicusStrategy]
  }
  deriving (Show, Eq, Generic)

data FicusStrategy
  = FicusStrategySnippetScan
  | FicusStrategyVendetta
  deriving (Show, Eq, Generic)

-- A flag for ficus paired with a proper strategy or pseudo-strategy.
-- @Walk@ and @All@ are pseudo-strategies which accept similar flags,
-- but expand into a subset of strategies in ficus.
data FicusPerStrategyFlag
  = Walk FicusWalkFlag
  | All FicusAllFlag
  | SnippetScan FicusSnippetScanFlag
  | Noop FicusNoopFlag
  | Hash FicusHashFlag
  | Vendetta FicusVendettaFlag
  deriving (Show, Eq, Generic)

data FicusAnalysisFlag
  = AllExtensions
  | SkipHiddenFiles
  | Gitignore
  deriving (Show, Eq)

newtype FicusAllFlag = FicusAllFlag FicusAnalysisFlag deriving (Show, Eq)

newtype FicusWalkFlag = FicusWalkFlag FicusAnalysisFlag deriving (Show, Eq)

newtype FicusNoopFlag = FicusNoopFlag FicusAnalysisFlag deriving (Show, Eq)

newtype FicusHashFlag = FicusHashFlag FicusAnalysisFlag deriving (Show, Eq)

data FicusSnippetScanFlag
  = SnippetScanCommonFlag FicusAnalysisFlag
  | SnippetScanBatchLen Int
  deriving (Show, Eq)

data FicusVendettaFlag
  = VendettaCommonFlag FicusAnalysisFlag
  | VendettaBatchLen Int
  deriving (Show, Eq)

-- | The program ficus should run, and the arguments that lead its command line.
-- ficus appends the target and its own @--output@ after these.
data WorkflowExecutable = WorkflowExecutable
  { workflowExecutableProgram :: Text
  , workflowExecutableArgs :: [Text]
  }
  deriving (Eq, Ord, Show, Generic)

-- | @Executable@ is the one type in the run artifact serde does /not/ rename, so
-- its keys stay lowercase while the artifact around it is camelCase.
instance ToJSON WorkflowExecutable where
  toJSON WorkflowExecutable{..} =
    object
      [ "program" .= workflowExecutableProgram
      , "args" .= workflowExecutableArgs
      ]

-- | ficus's limits on one workflow run: seconds without any output from the
-- child, and seconds in all, before ficus reaps it.
data WorkflowTimeouts = WorkflowTimeouts
  { workflowIdleTimeoutSeconds :: Int
  , workflowTotalTimeoutSeconds :: Int
  }
  deriving (Eq, Ord, Show, Generic)

-- | The run artifact handed to @ficus x-workflow@ on stdin.
data WorkflowRunArtifact = WorkflowRunArtifact
  { workflowArtifactExecutable :: WorkflowExecutable
  , workflowArtifactTarget :: Path Abs Dir
  , workflowArtifactWorkingDirectory :: Path Abs Dir
  , workflowArtifactTimeouts :: Maybe WorkflowTimeouts
  }
  deriving (Eq, Ord, Show, Generic)

-- | @version@ must be exactly 1: ficus rejects any other value rather than
-- defaulting. @idleTimeoutSeconds@ and @totalTimeoutSeconds@ carry serde
-- defaults on the ficus side, so they are written only for a program that
-- needs other limits; every other program's artifact stays as it was.
instance ToJSON WorkflowRunArtifact where
  toJSON WorkflowRunArtifact{..} =
    object $
      [ "version" .= (1 :: Int)
      , "executable" .= workflowArtifactExecutable
      , "target" .= toFilePath workflowArtifactTarget
      , "workingDirectory" .= toFilePath workflowArtifactWorkingDirectory
      ]
        <> foldMap timeoutFields workflowArtifactTimeouts
    where
      timeoutFields WorkflowTimeouts{..} =
        [ "idleTimeoutSeconds" .= workflowIdleTimeoutSeconds
        , "totalTimeoutSeconds" .= workflowTotalTimeoutSeconds
        ]

-- | The run artifact for @program@ over @target@, run from @scratch@.
workflowRunArtifact :: WorkflowProgram -> Path Abs Dir -> Path Abs Dir -> WorkflowRunArtifact
workflowRunArtifact program target scratch =
  WorkflowRunArtifact (downloadedWorkflowExecutable program) target scratch (workflowProgramTimeouts program)

-- | ficus's limits for @program@, or 'Nothing' for its defaults (120 seconds
-- without output, 900 in all).
--
-- The crypto and AI analyzers' model calls (work units, and verification
-- batches) each run up to 300 seconds, a bound each analyzer enforces itself,
-- and report progress when they finish, so two minutes of quiet is not a hang
-- there. Each budgets its whole run to finish inside the total (see
-- 'workflowProgramEnv').
workflowProgramTimeouts :: WorkflowProgram -> Maybe WorkflowTimeouts
workflowProgramTimeouts = \case
  DependencyUsageAnalyzer -> Nothing
  CryptoAnalyzer -> Just (WorkflowTimeouts 600 1800)
  AiAnalyzer -> Just (WorkflowTimeouts 600 1800)

-- | Environment variables ficus passes through to @program@, on top of the
-- inherited environment. The crypto and AI analyzers are each told their time
-- budget, in their own variable: the total timeout less three minutes to
-- assemble, verify and report what they have.
workflowProgramEnv :: WorkflowProgram -> Map Text Text
workflowProgramEnv program = case (program, workflowProgramTimeouts program) of
  (CryptoAnalyzer, Just timeouts) -> budget "CRYPTO_USAGE_TIME_BUDGET_SECONDS" timeouts
  (AiAnalyzer, Just timeouts) -> budget "AI_INVENTORY_TIME_BUDGET_SECONDS" timeouts
  _ -> Map.empty
  where
    budget :: Text -> WorkflowTimeouts -> Map Text Text
    budget variable timeouts =
      Map.singleton variable . toText . show $
        workflowTotalTimeoutSeconds timeouts - 180

-- | The variable that tells a workflow analyzer which directories the project
-- names in @paths.exclude@ (in @.fossa.yml@) or @--exclude-path@: a JSON array
-- of paths relative to the analyzed directory. Only those literal directories
-- are passed: glob entries, @paths.only@, target filters and the default
-- non-production directories the dependency scan skips are not. A contract
-- with the analyzer (@EXCLUDED_PATHS_VARIABLE@ in its
-- @packages/repository-agent/src/repositoryTools.ts@), whose file listings
-- leave those directories out.
excludedPathsVariable :: Text
excludedPathsVariable = "FOSSA_ANALYZER_EXCLUDED_PATHS"

-- | The project's excluded directories, in 'excludedPathsVariable'. Set for
-- every workflow program, since each lists the repository's files itself (the
-- dependency-usage analyzer's codebase-exposure step included), and only when
-- the project excludes something.
workflowExcludedPathsEnv :: [Path Rel Dir] -> Map Text Text
workflowExcludedPathsEnv excluded
  | null excluded = Map.empty
  | otherwise =
      Map.singleton excludedPathsVariable . decodeUtf8 . BL.toStrict . encode $ map toFilePath excluded

-- | The analyzers @ficus x-workflow@ downloads and runs. Each is its own
-- executable in the analyzer release; ficus picks the release asset by the
-- 'workflowProgramName' in the run artifact and refuses any other name.
data WorkflowProgram
  = -- | Dependency linking, distribution and provenance (@--x-workflow@).
    DependencyUsageAnalyzer
  | -- | The cryptography the project uses (@--x-crypto-workflow@).
    CryptoAnalyzer
  | -- | The AI the project uses and ships with (@--x-ai-workflow@).
    AiAnalyzer
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The executable name ficus selects the release asset by. A contract with
-- ficus (@WorkflowProgram@ in @ficus/src/workflow/release.rs@) and with the
-- analyzer release that names its assets after it.
workflowProgramName :: WorkflowProgram -> Text
workflowProgramName = \case
  DependencyUsageAnalyzer -> "fossa-dependency-usage-analyzer"
  CryptoAnalyzer -> "fossa-crypto-analyzer"
  AiAnalyzer -> "fossa-ai-analyzer"

-- | Whether a workflow result belongs to @program@, by the same rule the
-- analysis service reads rows by: a crypto result carries a top-level
-- @cryptoAnalysis@ key, an AI result an @aiInventory@ key, and a
-- dependency-usage result neither. An embedded ficus older
-- than program selection runs the dependency-usage analyzer whatever it is
-- asked; uploaded as the crypto row, that result would become the newest
-- dependency-usage row and hide the real one.
resultMatchesProgram :: WorkflowProgram -> Value -> Bool
resultMatchesProgram program result = case program of
  CryptoAnalyzer -> hasBody "cryptoAnalysis"
  AiAnalyzer -> hasBody "aiInventory"
  DependencyUsageAnalyzer -> not (hasBody "cryptoAnalysis" || hasBody "aiInventory")
  where
    hasBody key = case result of
      Object body -> KeyMap.member key body
      _ -> False

-- | The executable section ficus expects in a run artifact for @program@.
--
-- ficus downloads the workflow executable itself: @program@ names which of the
-- release's executables to download, never a path. @args@ stays empty: ficus
-- places them before the target on the downloaded program's command line,
-- where anything this side invented would be a stray argument.
downloadedWorkflowExecutable :: WorkflowProgram -> WorkflowExecutable
downloadedWorkflowExecutable program = WorkflowExecutable (workflowProgramName program) []

-- | What ficus reports about a workflow run, carried as a JSON string in the
-- observation payload of a @workflow@-strategy finding.
data WorkflowEvent
  = WorkflowStarted
      { workflowResolvedProgram :: Text
      , workflowAnalyzerVersion :: Text
      }
  | WorkflowStepCompleted Text
  | WorkflowResult Value
  | WorkflowFailed
      { workflowFailureReason :: Text
      , workflowFailureStderrTail :: Text
      }
  deriving (Eq, Show, Generic)

-- | @exitCode@ and @timeout@ are dropped: both are optional on the wire and
-- @reason@ already renders them in prose.
instance FromJSON WorkflowEvent where
  parseJSON = withObject "WorkflowEvent" $ \obj -> do
    eventType <- obj .: "type" :: Parser Text
    case eventType of
      "workflow-started" ->
        WorkflowStarted
          <$> obj .: "resolvedProgram"
          <*> obj .: "analyzerVersion"
      "step-completed" -> WorkflowStepCompleted <$> obj .: "step"
      "workflow-result" -> WorkflowResult <$> obj .: "result"
      "workflow-failed" ->
        WorkflowFailed
          <$> obj .: "reason"
          <*> obj .: "stderrTail"
      other -> fail $ "unknown workflow event type: " <> toString other

-- | Findings on any other strategy belong to another consumer. A workflow
-- payload this version cannot decode comes back as 'Left' holding it verbatim:
-- dropping it silently reports version skew as "ficus produced no result".
findingToWorkflowEvent :: FicusFinding -> Maybe (Either Text WorkflowEvent)
findingToWorkflowEvent (FicusFinding (FicusMessageData strategy payload))
  | Text.toLower strategy == "workflow" = Just $ maybe (Left payload) Right (decodeStrictText payload)
findingToWorkflowEvent _ = Nothing

-- | Debug-bundle key a workflow's result is recorded under. The
-- dependency-usage key predates the crypto analyzer and is kept as it was.
workflowResultJson :: WorkflowProgram -> Text
workflowResultJson = \case
  DependencyUsageAnalyzer -> "workflow.result.json"
  CryptoAnalyzer -> "workflow.crypto.result.json"
  AiAnalyzer -> "workflow.ai.result.json"
