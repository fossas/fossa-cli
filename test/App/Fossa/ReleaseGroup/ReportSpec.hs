module App.Fossa.ReleaseGroup.ReportSpec (
  spec,
) where

import App.Fossa.Config.ReleaseGroup.Report (ReportConfig (..), ReportOpts (formatOpts), subcommand)
import App.Fossa.Config.Report (ReportOutputFormat (ReportJson))
import App.Fossa.Config.Utils (parseArgString)
import App.Fossa.ReleaseGroup.Report (reportMain)
import App.Types (LocatorType (LocatorTypeOther), ProjectRevision (..))
import Control.Algebra (Has)
import Control.Carrier.FossaApiClient.Internal.FossaAPIV1 (FossaError (..), FossaPublicFacingError (..))
import Control.Effect.Diagnostics (Diagnostics, errorBoundary)
import Control.Effect.FossaApiClient (FossaApiClientF (..))
import Control.Effect.Lift (Lift)
import Control.Timeout (Duration (MilliSeconds))
import Data.String.Conversion (toString)
import Data.Text (Text)
import Diag.Result (Result (..), renderFailure)
import Effect.Logger (renderIt)
import Fossa.API.CoreTypes (JobStatus (..), JobToken (..), QueuedReport (..), ReleaseGroupRelease (releaseGroupReleaseProjects, releaseGroupReleaseScanned), ReleaseProject (releaseProjectRevisionId), ReportId (..))
import Fossa.API.Types (Build (..), BuildStatus (StatusFailed), BuildTask (..), RevisionDependencyCache (..), RevisionDependencyCacheStatus (..))
import Network.HTTP.Client (defaultRequest)
import Network.HTTP.Types (Status, status401, status503)
import Options.Applicative (subparser)
import System.Exit (ExitCode (ExitFailure))
import Test.Effect (expectFailure', expectFatal', it', shouldContain')
import Test.Fixtures qualified as Fixtures
import Test.Hspec (Spec, describe, it, shouldBe, shouldThrow)
import Test.MockApi (MockApi, alwaysReturns, fails, failsWith, returnsOnce)

reportConfig :: ReportConfig
reportConfig =
  ReportConfig
    { apiOpts = Fixtures.apiOpts
    , releaseGroupTitle = "example-title"
    , releaseGroupReleaseTitle = "example-release-title"
    , outputFormat = ReportJson
    , timeoutDuration = MilliSeconds 5000
    }

job :: JobToken
job = JobToken "example-job"

reportId :: ReportId
reportId = ReportId "example-report"

customProject, gitProject, archiveProject :: (ProjectRevision, LocatorType)
customProject = (revision "example", LocatorTypeOther "custom")
gitProject = (revision "github.com/example/project", LocatorTypeOther "git")
archiveProject = (revision "example", LocatorTypeOther "archive")

revision :: Text -> ProjectRevision
revision name = ProjectRevision{projectName = name, projectRevision = "123", projectBranch = Nothing, projectGitRemote = Nothing}

-- | The organization in 'Fixtures.organizationWithPreflightChecks' has the ID 42.
releaseOf :: [Text] -> ReleaseGroupRelease
releaseOf locators =
  Fixtures.release
    { releaseGroupReleaseProjects = map (\locator -> Fixtures.releaseProject{releaseProjectRevisionId = locator}) locators
    }

expectRelease :: Has MockApi sig m => [Text] -> m ()
expectRelease locators = do
  GetOrganization `returnsOnce` Fixtures.organizationWithPreflightChecks
  GetTokenType `returnsOnce` Fixtures.fullAccessToken
  ResolveReleaseGroupRelease "example-title" "example-release-title" `returnsOnce` Fixtures.releaseGroupReleaseLookup
  GetReleaseGroupReleases 1 `returnsOnce` [releaseOf locators]

expectScanned :: Has MockApi sig m => (ProjectRevision, LocatorType) -> m ()
expectScanned (project, locatorType) = do
  GetLatestBuild project locatorType `returnsOnce` Fixtures.successfulBuild
  GetRevisionDependencyCacheStatus project locatorType `returnsOnce` RevisionDependencyCache Ready

expectReportQueued :: Has MockApi sig m => m ()
expectReportQueued = QueueReleaseGroupReport 1 2 ReportJson `returnsOnce` QueuedReport job (Just reportId)

expectReportFetched :: Has MockApi sig m => m ()
expectReportFetched = GetReleaseGroupReport reportId ReportJson `returnsOnce` Fixtures.attributionReportAsSerializedJson

expectFatalWith :: (Has Diagnostics sig m, Has (Lift IO) sig m) => Text -> m () -> m ()
expectFatalWith text action = do
  result <- errorBoundary action
  case result of
    Failure warnings errors -> toString (renderIt $ renderFailure warnings errors "An issue occurred") `shouldContain'` toString text
    Success _ _ -> expectFailure' result

apiError :: Status -> FossaError
apiError status = BackendPublicFacingError status $ FossaPublicFacingError "example-message" "example-uuid"

spec :: Spec
spec = describe "Release group report" $ do
  it "should require the report type" $ do
    let parse = parseArgString . subparser $ subcommand id
    opts <- parse "report attribution --format json"
    formatOpts opts `shouldBe` Just "json"
    parse "report --format json" `shouldThrow` (== ExitFailure 1)

  it' "should fetch the report once its job finishes" $ do
    expectRelease ["custom+42/example$123"]
    expectScanned customProject
    expectReportQueued
    GetJobStatus job `returnsOnce` JobPending
    GetApiOpts `returnsOnce` Fixtures.apiOpts -- It needs to fetch the poll delay
    GetJobStatus job `returnsOnce` JobFinished
    expectReportFetched
    reportMain reportConfig

  it' "should wait for every project in the release to be scanned" $ do
    GetApiOpts `alwaysReturns` Fixtures.apiOpts
    expectRelease ["custom+42/example$123", "git+github.com/example/project$123", "archive+42/example$123"]
    uncurry GetLatestBuild customProject `returnsOnce` Fixtures.pendingBuild
    expectScanned customProject
    uncurry GetRevisionDependencyCacheStatus gitProject `returnsOnce` RevisionDependencyCache Waiting
    expectScanned gitProject
    expectScanned archiveProject
    expectReportQueued
    GetJobStatus job `returnsOnce` JobFinished
    expectReportFetched
    reportMain reportConfig

  it' "should name the project whose scan failed, and queue nothing" $ do
    expectRelease ["custom+42/example$123", "git+github.com/example/project$123"]
    expectScanned customProject
    uncurry GetLatestBuild gitProject `returnsOnce` Fixtures.successfulBuild{buildTask = BuildTask StatusFailed}
    expectFatalWith "git+github.com/example/project$123" $ reportMain reportConfig

  it' "should name the project whose scan never finishes, and queue nothing" $ do
    GetApiOpts `alwaysReturns` Fixtures.apiOpts
    expectRelease ["custom+42/example$123"]
    uncurry GetLatestBuild customProject `alwaysReturns` Fixtures.pendingBuild
    expectFatalWith "custom+42/example$123" $ reportMain reportConfig{timeoutDuration = MilliSeconds 100}

  it' "should wait for FOSSA to scan a new release" $ do
    GetApiOpts `alwaysReturns` Fixtures.apiOpts
    GetReleaseGroupReleases 1 `returnsOnce` [(releaseOf []){releaseGroupReleaseScanned = False}]
    expectRelease []
    expectReportQueued
    GetJobStatus job `returnsOnce` JobFinished
    expectReportFetched
    reportMain reportConfig

  it' "should try again after a temporary failure" $ do
    GetApiOpts `alwaysReturns` Fixtures.apiOpts
    expectRelease ["custom+42/example$123"]
    uncurry GetLatestBuild customProject `failsWith` NoResponseDataError defaultRequest
    expectScanned customProject
    expectReportQueued
    GetJobStatus job `failsWith` apiError status503
    GetJobStatus job `returnsOnce` JobFinished
    GetReleaseGroupReport reportId ReportJson `failsWith` ResponseBodyTooShortError defaultRequest 2 1
    expectReportFetched
    reportMain reportConfig

  it' "should stop at a permanent failure" $ do
    expectRelease []
    expectReportQueued
    GetJobStatus job `failsWith` apiError status401
    expectFatal' $ reportMain reportConfig

  it' "should die if the job fails" $ do
    expectRelease []
    expectReportQueued
    GetJobStatus job `returnsOnce` JobFailed
    expectFatal' $ reportMain reportConfig

  it' "should timeout if the job never finishes" $ do
    expectRelease []
    expectReportQueued
    GetJobStatus job `alwaysReturns` JobPending
    GetApiOpts `alwaysReturns` Fixtures.apiOpts
    expectFatal' $ reportMain reportConfig{timeoutDuration = MilliSeconds 100}

  it' "should queue nothing if the release group or release does not exist" $ do
    GetOrganization `returnsOnce` Fixtures.organizationWithPreflightChecks
    GetTokenType `returnsOnce` Fixtures.fullAccessToken
    ResolveReleaseGroupRelease "example-title" "example-release-title" `fails` "not found"
    expectFatal' $ reportMain reportConfig

  it' "should queue nothing for a push-only API key" $ do
    GetOrganization `returnsOnce` Fixtures.organizationWithPreflightChecks
    GetTokenType `returnsOnce` Fixtures.pushToken
    expectFatal' $ reportMain reportConfig

  it' "should die if the server can only email the report" $ do
    expectRelease []
    QueueReleaseGroupReport 1 2 ReportJson `returnsOnce` QueuedReport job Nothing
    expectFatal' $ reportMain reportConfig
