module App.Fossa.ReleaseGroup.ReportSpec (
  spec,
) where

import App.Fossa.Config.ReleaseGroup.Report (ReportConfig (..))
import App.Fossa.Config.Report (ReportOutputFormat (ReportJson))
import App.Fossa.ReleaseGroup.Report (reportMain)
import Control.Algebra (Has)
import Control.Effect.FossaApiClient (FossaApiClientF (..))
import Control.Timeout (Duration (MilliSeconds))
import Fossa.API.CoreTypes (JobStatus (..), JobToken (..), QueuedReport (..), ReportId (..))
import Test.Effect (expectFatal', it')
import Test.Fixtures qualified as Fixtures
import Test.Hspec (Spec, describe)
import Test.MockApi (MockApi, alwaysReturns, fails, returnsOnce)

reportConfig :: ReportConfig
reportConfig =
  ReportConfig
    { apiOpts = Fixtures.apiOpts
    , releaseGroupTitle = "example-title"
    , releaseGroupReleaseTitle = "example-release-title"
    , outputFormat = ReportJson
    , timeoutDuration = MilliSeconds 100
    }

job :: JobToken
job = JobToken "example-job"

reportId :: ReportId
reportId = ReportId "example-report"

expectFullAccessToken :: Has MockApi sig m => m ()
expectFullAccessToken = do
  GetOrganization `returnsOnce` Fixtures.organizationWithPreflightChecks
  GetTokenType `returnsOnce` Fixtures.fullAccessToken

expectReportQueued :: Has MockApi sig m => m ()
expectReportQueued = do
  ResolveReleaseGroupRelease "example-title" "example-release-title" `returnsOnce` Fixtures.releaseGroupReleaseLookup
  QueueReleaseGroupReport 1 2 ReportJson `returnsOnce` QueuedReport job (Just reportId)

spec :: Spec
spec = describe "Release group report" $ do
  it' "should fetch the report once its job finishes" $ do
    expectFullAccessToken
    expectReportQueued
    GetJobStatus job `returnsOnce` JobPending
    GetApiOpts `returnsOnce` Fixtures.apiOpts -- It needs to fetch the poll delay
    GetJobStatus job `returnsOnce` JobFinished
    GetReleaseGroupReport reportId ReportJson `returnsOnce` Fixtures.attributionReportAsSerializedJson
    reportMain reportConfig{timeoutDuration = MilliSeconds 5000}

  it' "should die if the job fails" $ do
    expectFullAccessToken
    expectReportQueued
    GetJobStatus job `returnsOnce` JobFailed
    expectFatal' $ reportMain reportConfig

  it' "should timeout if the job never finishes" $ do
    expectFullAccessToken
    expectReportQueued
    GetJobStatus job `alwaysReturns` JobPending
    GetApiOpts `alwaysReturns` Fixtures.apiOpts
    expectFatal' $ reportMain reportConfig

  it' "should queue nothing if the release group or release does not exist" $ do
    expectFullAccessToken
    ResolveReleaseGroupRelease "example-title" "example-release-title" `fails` "not found"
    expectFatal' $ reportMain reportConfig

  it' "should queue nothing for a push-only API key" $ do
    GetOrganization `returnsOnce` Fixtures.organizationWithPreflightChecks
    GetTokenType `returnsOnce` Fixtures.pushToken
    expectFatal' $ reportMain reportConfig

  it' "should die if the server can only email the report" $ do
    expectFullAccessToken
    ResolveReleaseGroupRelease "example-title" "example-release-title" `returnsOnce` Fixtures.releaseGroupReleaseLookup
    QueueReleaseGroupReport 1 2 ReportJson `returnsOnce` QueuedReport job Nothing
    expectFatal' $ reportMain reportConfig
