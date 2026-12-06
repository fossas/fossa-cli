{-# LANGUAGE RecordWildCards #-}

module App.Fossa.SBOM.Analyze (
  analyze,
  analyzeInternal,
) where

import App.Fossa.API.BuildLink (getFossaBuildUrl)
import App.Fossa.Analyze.Upload (buildProjectSummary)
import App.Fossa.Config.SBOM
import App.Fossa.Config.SBOM.Analyze (BinscanSettings (..), JsonOutput (JsonOutput), SBOMAnalyzeConfig (..))
import App.Fossa.PreflightChecks (PreflightCommandChecks (..), preflightChecks)
import App.Types (ComponentUploadFileType (..), ProjectMetadata (..), ProjectRevision (..))
import Control.Carrier.Debug (Debug)
import Control.Carrier.Diagnostics qualified as Diag
import Control.Carrier.FossaApiClient (runFossaApiClient)
import Control.Carrier.StickyLogger (StickyLogger, logSticky, runStickyLogger)
import Control.Carrier.Telemetry.Types (CountableCliFeature (SBOMAnalyzeUsage))
import Control.Effect.FossaApiClient (FossaApiClient, PackageRevision (PackageRevision), getOrganization, getSignedUploadUrl, queueSBOMBuild, uploadArchive)
import Control.Effect.Lift
import Control.Effect.Telemetry (Telemetry, trackUsage)
import Control.Monad (void, when)
import Data.Aeson qualified as Aeson
import Data.Flag (fromFlag)
import Data.Foldable (traverse_)
import Data.String.Conversion (ConvertUtf8 (..), toString, toText)
import Data.Text (Text)
import Effect.Logger (Logger, logDebug, logInfo, logStdout)
import Fossa.API.Types
import Prettyprinter (Pretty (pretty))
import Srclib.Types (Locator (..))
import Data.ByteString.Lazy qualified as BL
import Data.Text qualified as Text
import System.Directory (getTemporaryDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>), takeFileName)
import System.Process.Typed (proc, readProcess)
import System.Timeout (timeout)

analyze ::
  ( Has Diag.Diagnostics sig m
  , Has (Lift IO) sig m
  , Has Logger sig m
  , Has Debug sig m
  , Has Telemetry sig m
  ) =>
  SBOMAnalyzeConfig ->
  m ()
analyze config = do
  let metadata = ProjectMetadata Nothing Nothing Nothing Nothing (sbomTeam config) Nothing [] Nothing
  let apiOpts = sbomApiOpts config
  trackUsage SBOMAnalyzeUsage
  void . runFossaApiClient apiOpts . preflightChecks $ AnalyzeChecks (sbomRevision config) metadata
  runFossaApiClient apiOpts . runStickyLogger (severity config) $ analyzeInternal config

analyzeInternal ::
  ( Has Diag.Diagnostics sig m
  , Has StickyLogger sig m
  , Has Logger sig m
  , Has FossaApiClient sig m
  , Has (Lift IO) sig m
  ) =>
  SBOMAnalyzeConfig ->
  m ()
analyzeInternal config = do
  let revision = sbomRevision config
  void $ uploadSBOM config

  let archive = Archive (projectName revision) (projectRevision revision) Nothing Nothing
  _ <- queueSBOMBuild archive (sbomTeam config) (sbomRebuild config)

  -- The locator used in the URL has the organization ID on it, so we
  -- need to generate that locator before displaying it
  orgId <- organizationId <$> getOrganization
  let updateRevisionName :: Text -> ProjectRevision -> ProjectRevision
      updateRevisionName updateText r = r{projectName = updateText <> "/" <> projectName r}
      revisionWithOrganization = updateRevisionName (toText $ show orgId) revision
      locator = Locator "sbom" (projectName revisionWithOrganization) (Just $ projectRevision revision)
  logSticky $ "uploaded to " <> toText locator
  buildUrl <- getFossaBuildUrl revisionWithOrganization locator

  traverse_
    logInfo
    [ "============================================================"
    , ""
    , "    View FOSSA Report:"
    , "    " <> pretty buildUrl
    , ""
    , "============================================================"
    ]

  when (fromFlag JsonOutput $ sbomOutputJson config) $ do
    summary <- buildProjectSummary revision locator buildUrl
    logStdout . decodeUtf8 $ Aeson.encode summary

uploadSBOM ::
  ( Has StickyLogger sig m
  , Has FossaApiClient sig m
  , Has Logger sig m
  , Has (Lift IO) sig m
  , Has Diag.Diagnostics sig m
  ) =>
  SBOMAnalyzeConfig ->
  m ()
uploadSBOM config = do
  let revision = sbomRevision config
  signedURL <- getSignedUploadUrl SBOMUpload $ PackageRevision (projectName revision) (projectRevision revision)
  let given = toString . unSBOMFile $ sbomPath config
  path <- case sbomBinscan config of
    Nothing -> pure given
    Just settings -> runBinscan settings given

  logSticky $ "Uploading '" <> (projectName revision) <> "' to secure S3 bucket"
  res <- uploadArchive signedURL path
  logDebug . pretty $ (decodeUtf8 @Text res)

  pure ()

-- | Experimental (hack week): build the SBOM of a binary locally with binscan, inside hard limits: binscan's own
-- --max-seconds and --max-rss (it stops opening containers past them and returns what it found), and a wall-clock
-- backstop here that terminates the process 30 seconds after its own limit.
runBinscan ::
  ( Has (Lift IO) sig m
  , Has Diag.Diagnostics sig m
  , Has Logger sig m
  ) =>
  BinscanSettings ->
  FilePath ->
  m FilePath
runBinscan BinscanSettings{..} binary = do
  logInfo . pretty $ "binscan: building the SBOM of " <> toText binary <> " locally (limits: " <> toText (show binscanMaxSeconds) <> " s, " <> toText (show binscanMaxRssMb) <> " MB)"
  let args = [binary, "--format", "cyclonedx", "--compact", "--max-seconds", show binscanMaxSeconds, "--max-rss", show (binscanMaxRssMb * 1048576)]
  result <- sendIO . timeout ((binscanMaxSeconds + 30) * 1000000) . readProcess $ proc binscanCli args
  case result of
    Nothing -> Diag.fatalText "binscan did not finish inside its time limit"
    Just (ExitFailure code, _, err) -> Diag.fatalText $ "binscan failed (exit " <> toText (show code) <> "): " <> Text.take 400 (decodeUtf8 (BL.toStrict err))
    Just (ExitSuccess, out, _) -> do
      tmp <- sendIO getTemporaryDirectory
      let sbom = tmp </> (takeFileName binary <> ".binscan.cdx.json")
      sendIO $ BL.writeFile sbom out
      logInfo . pretty $ "binscan: SBOM written to " <> toText sbom
      pure sbom

