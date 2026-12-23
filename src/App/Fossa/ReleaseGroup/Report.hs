{-# LANGUAGE OverloadedRecordDot #-}

module App.Fossa.ReleaseGroup.Report (
  reportMain,
) where

import App.Fossa.API.BuildWait (pauseForRetry, waitForBuild, waitForValidDependenciesCache)
import App.Fossa.Config.ReleaseGroup.Report (ReportConfig (..))
import App.Fossa.PreflightChecks (PreflightCommandChecks (ReportChecks), preflightChecks)
import App.Types (LocatorType (LocatorTypeOther), ProjectRevision (..))
import Control.Algebra (Has)
import Control.Carrier.FossaApiClient.Internal.FossaAPIV1 (isTemporaryFailure)
import Control.Effect.Diagnostics (Diagnostics, errCtx, errHelp, errorBoundary, fatalText, fromMaybeText, rethrow)
import Control.Effect.FossaApiClient (FossaApiClient, getJobStatus, getReleaseGroupReleases, getReleaseGroupReport, queueReleaseGroupReport, resolveReleaseGroupRelease)
import Control.Effect.Lift (Lift, sendIO)
import Control.Effect.StickyLogger (StickyLogger, logSticky)
import Control.Monad (when)
import Control.Timeout (Cancel, shouldCancelRightNow, timeout')
import Data.Foldable (find, for_)
import Data.Maybe (fromMaybe, isNothing)
import Data.String.Conversion (showText)
import Data.Text (Text)
import Data.Text qualified as Text
import Diag.Result (resultToMaybe)
import Effect.Logger (Logger, logInfo, logStdout, logWarn)
import Fossa.API.CoreTypes (JobStatus (..), QueuedReport (..), ReleaseGroupRelease (..), ReleaseGroupReleaseLookup (..), ReleaseProject (..))
import Fossa.API.Types (OrgId, Organization (organizationId))
import Srclib.Types (Locator (..), parseLocator)

reportMain ::
  ( Has Diagnostics sig m
  , Has FossaApiClient sig m
  , Has (Lift IO) sig m
  , Has Logger sig m
  , Has StickyLogger sig m
  ) =>
  ReportConfig ->
  m ()
reportMain config = timeout' config.timeoutDuration $ \cancel -> do
  logInfo "Running FOSSA release-group report attribution"

  org <- preflightChecks ReportChecks

  ids <- resolveReleaseGroupRelease config.releaseGroupTitle config.releaseGroupReleaseTitle

  -- A report leaves out whatever FOSSA hasn't finished scanning.
  logSticky "[ Waiting for scans to finish... ]"
  let isScanned release = releaseGroupReleaseId release == lookupReleaseId ids && releaseGroupReleaseScanned release
  release <-
    errCtx ("Waiting for FOSSA to scan the release" :: Text) . poll cancel $
      find isScanned <$> getReleaseGroupReleases (lookupReleaseGroupId ids)
  for_ (releaseGroupReleaseProjects release) $ \project -> do
    let (revision, locatorType) = parseRevision (organizationId org) $ releaseProjectRevisionId project
    errCtx ("Waiting for FOSSA to scan the project " <> releaseProjectRevisionId project) . poll cancel $ do
      waitForBuild revision locatorType cancel
      -- `fossa report` also waits for the project's issues. This report doesn't use
      -- them, and FOSSA only shows them to users who can edit the project.
      waitForValidDependenciesCache revision cancel locatorType
      pure $ Just ()

  queued <- queueReleaseGroupReport (lookupReleaseGroupId ids) (lookupReleaseId ids) config.outputFormat
  reportId <-
    errHelp ("Update your FOSSA server to use this command" :: Text)
      . fromMaybeText "This FOSSA server emails release group reports instead of returning them to the CLI"
      $ queuedReportId queued

  logSticky "[ Waiting for the report... ]"
  poll cancel $
    getJobStatus (queuedReportJob queued) >>= \case
      JobFinished -> pure $ Just ()
      JobFailed -> fatalText "FOSSA could not generate the report"
      JobPending -> pure Nothing

  report <- poll cancel $ Just <$> getReleaseGroupReport reportId config.outputFormat
  logStdout report

-- | A release lists its projects like @custom+123/project$revision@ or
-- @git+github.com/example/project$revision@. This takes the organization's ID
-- off because the API client adds it.
parseRevision :: OrgId -> Text -> (ProjectRevision, LocatorType)
parseRevision orgId text =
  ( ProjectRevision
      { projectName = fromMaybe project $ Text.stripPrefix (showText orgId <> "/") project
      , projectRevision = fromMaybe "" $ locatorRevision locator
      , projectBranch = Nothing
      , projectGitRemote = Nothing
      }
  , LocatorTypeOther $ locatorFetcher locator
  )
  where
    locator = parseLocator text
    project = locatorProject locator

-- | Check until there's a result or the timeout expires. A failure that should
-- pass, like a dropped connection, doesn't stop it.
poll ::
  ( Has Diagnostics sig m
  , Has FossaApiClient sig m
  , Has (Lift IO) sig m
  , Has Logger sig m
  ) =>
  Cancel ->
  m (Maybe a) ->
  m a
poll cancel check = do
  result <- errorBoundary check
  timedOut <- sendIO $ shouldCancelRightNow cancel
  let isPending = maybe False isNothing $ resultToMaybe result
      failed = isTemporaryFailure result
  if (isPending || failed) && not timedOut
    then do
      when failed $ logWarn "A request to FOSSA failed. Trying again..."
      pauseForRetry
      poll cancel check
    else rethrow result >>= fromMaybeText "The report was not ready before the --timeout duration expired"
