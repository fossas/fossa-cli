{-# LANGUAGE OverloadedRecordDot #-}

module App.Fossa.ReleaseGroup.Report (
  reportMain,
) where

import App.Fossa.API.BuildWait (pauseForRetry)
import App.Fossa.Config.ReleaseGroup.Report (ReportConfig (..))
import App.Fossa.PreflightChecks (PreflightCommandChecks (ReportChecks), preflightChecks)
import Control.Algebra (Has)
import Control.Effect.Diagnostics (Diagnostics, errHelp, fatalText, fromMaybeText)
import Control.Effect.FossaApiClient (FossaApiClient, getJobStatus, getReleaseGroupReport, queueReleaseGroupReport, resolveReleaseGroupRelease)
import Control.Effect.Lift (Lift)
import Control.Effect.StickyLogger (StickyLogger, logSticky)
import Control.Monad (void)
import Control.Timeout (Cancel, checkForCancel, timeout')
import Data.Text (Text)
import Effect.Logger (Logger, logInfo, logStdout)
import Fossa.API.CoreTypes (JobStatus (..), JobToken, QueuedReport (..), ReleaseGroupReleaseLookup (..))

reportMain ::
  ( Has Diagnostics sig m
  , Has FossaApiClient sig m
  , Has (Lift IO) sig m
  , Has Logger sig m
  , Has StickyLogger sig m
  ) =>
  ReportConfig ->
  m ()
reportMain config = do
  logInfo "Running FOSSA release-group report"

  void $ preflightChecks ReportChecks

  ids <- resolveReleaseGroupRelease config.releaseGroupTitle config.releaseGroupReleaseTitle
  queued <- queueReleaseGroupReport (lookupReleaseGroupId ids) (lookupReleaseId ids) config.outputFormat
  reportId <-
    errHelp ("Update your FOSSA server to use this command" :: Text)
      . fromMaybeText "This FOSSA server emails release group reports instead of returning them to the CLI"
      $ queuedReportId queued

  logSticky "[ Waiting for the report... ]"
  timeout' config.timeoutDuration $ waitForReport (queuedReportJob queued)

  report <- getReleaseGroupReport reportId config.outputFormat
  logStdout report

waitForReport ::
  ( Has Diagnostics sig m
  , Has FossaApiClient sig m
  , Has (Lift IO) sig m
  ) =>
  JobToken ->
  Cancel ->
  m ()
waitForReport job cancel = do
  checkForCancel ("The report was not ready before the --timeout duration expired" :: Text) cancel
  status <- getJobStatus job
  case status of
    JobFinished -> pure ()
    JobFailed -> fatalText "FOSSA could not generate the report"
    JobPending -> do
      pauseForRetry
      waitForReport job cancel
