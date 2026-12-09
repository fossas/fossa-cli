{-# LANGUAGE CPP #-}

module App.Fossa.SBOMAnalyzeSpec (spec) where

import App.Fossa.Analyze.Upload (buildProjectSummary)
import App.Fossa.Config.EnvironmentVars (EnvVars (..))
import App.Fossa.Config.SBOM.Analyze (BinscanSettings (..), JsonOutput (JsonOutput), SBOMAnalyzeConfig (..), SBOMAnalyzeOptions (..), cliParser, mergeOpts)
import App.Fossa.Config.SBOM.Common (SBOMFile (..))
import App.Fossa.Config.Utils (parseArgString)
import App.Fossa.SBOM.Analyze (analyzeInternal, binscanArgs, binscanLimitHit)
import App.Types (BaseDir (..), ComponentUploadFileType (..), DependencyRebuild (DependencyRebuildReuseCache), ProjectRevision (..))
import Control.Algebra (Has)
import Control.Carrier.Debug (ignoreDebug)
import Control.Carrier.Telemetry (withoutTelemetry)
import Control.Effect.FossaApiClient (FossaApiClientF (..), PackageRevision (..))
import Control.Monad (when)
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Flag (fromFlag, toFlag')
import Data.Foldable (for_)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Effect.Logger (Severity (SevInfo))
import Fossa.API.Types (Archive (..))
import Options.Applicative (execParserPure, getParseResult, info, prefs)
import Path.IO (getCurrentDir)
import Srclib.Types (Locator (..))
import Test.Effect (expectFatal', it', shouldBe')
import Test.Fixtures qualified as Fixtures
import Test.Hspec (Spec, describe, runIO)
import Test.MockApi (MockApi, alwaysReturns, returnsOnce, returnsOnceForAnyRequest, runMockApi)

spec :: Spec
spec = do
  describe "SBOM Analyze" $ do
    currDir <- runIO getCurrentDir
    it' "should upload a file" $ do
      let archive = Archive "somesbom" "1.2.3" Nothing Nothing
      let revision = ProjectRevision "somesbom" "1.2.3" Nothing Nothing
      let config = SBOMAnalyzeConfig (BaseDir currDir) Fixtures.apiOpts (SBOMFile "test/App/Fossa/SBOM/testdata/sampleCycloneDX.json") DependencyRebuildReuseCache Nothing (toFlag' False) revision Nothing SevInfo Nothing

      GetApiOpts `alwaysReturns` Fixtures.apiOpts
      expectOrganization
      expectGetSignedUrl PackageRevision{packageName = "somesbom", packageVersion = "1.2.3"}
      expectUploadArchive
      expectQueueSBOMBuild archive

      ignoreDebug . withoutTelemetry . runMockApi $ analyzeInternal config

    -- logStdout writes straight to stdout, so this checks the summary --json prints for
    -- the locator analyzeInternal builds in org 42.
    it' "should build the --json summary from the sbom locator" $ do
      let revision = ProjectRevision{projectName = "somesbom", projectRevision = "1.2.3", projectBranch = Nothing, projectGitRemote = Nothing}
          locator = Locator{locatorFetcher = "sbom", locatorProject = "42/somesbom", locatorRevision = Just "1.2.3"}
          url = "https://app.fossa.com/projects/sbom%2b42%2fsomesbom/refs/branch/master/1.2.3"
      summary <- buildProjectSummary revision locator url
      summary
        `shouldBe'` Aeson.object
          [ "project" .= ("42/somesbom" :: Text)
          , "projectId" .= ("sbom+42/somesbom" :: Text)
          , "revision" .= ("1.2.3" :: Text)
          , "branch" .= Aeson.Null
          , "url" .= url
          , "id" .= ("sbom+42/somesbom$1.2.3" :: Text)
          ]

  describe "SBOM Analyze cliParser" $ do
    it' "should default --json off" $ do
      opts <- parseArgString cliParser "test/App/Fossa/SBOM/testdata/sampleCycloneDX.json"
      fromFlag JsonOutput (jsonOutput opts) `shouldBe'` False

    it' "should parse --json into the options" $ do
      opts <- parseArgString cliParser "--json test/App/Fossa/SBOM/testdata/sampleCycloneDX.json"
      fromFlag JsonOutput (jsonOutput opts) `shouldBe'` True

    it' "should default binscan off" $ do
      opts <- parseArgString cliParser "test/App/Fossa/SBOM/testdata/sampleCycloneDX.json"
      binscanOpts opts `shouldBe'` Nothing

    it' "should default the binscan limits, with Locard off" $ do
      opts <- parseArgString cliParser "--experimental-binscan firmware.bin"
      binscanOpts opts `shouldBe'` Just binscanDefaults

    it' "should parse the binscan limits and --binscan-locard" $ do
      opts <- parseArgString cliParser "--experimental-binscan --binscan-max-seconds 60 --binscan-max-rss-mb 512 --binscan-locard firmware.bin"
      binscanOpts opts `shouldBe'` Just binscanDefaults{binscanMaxSeconds = 60, binscanMaxRssMb = 512, binscanLocard = toFlag' True}

    it' "should reject binscan options without --experimental-binscan" $
      for_ ["--binscan-locard", "--binscan-max-seconds 60", "--binscan-max-rss-mb 512"] $ \option ->
        parses (option <> " firmware.bin") `shouldBe'` False

    it' "should reject a binscan limit that is zero or too large to count in microseconds or bytes" $
      for_ ["--binscan-max-seconds 0", "--binscan-max-rss-mb 0", "--binscan-max-seconds 1000001", "--binscan-max-rss-mb 99999999999999999999"] $ \option ->
        parses ("--experimental-binscan " <> option <> " firmware.bin") `shouldBe'` False

  describe "SBOM Analyze mergeOpts with binscan" $ do
    it' "should name the project after a directory, with or without its trailing separator" $
      for_ ["test/App/Fossa/SBOM/testdata", "test/App/Fossa/SBOM/testdata/"] $ \input -> do
        opts <- parseArgString cliParser $ "--experimental-binscan " <> input
        config <- mergeOpts Nothing Nothing envVars opts
        projectName (sbomRevision config) `shouldBe'` "testdata"

    it' "should take a path that goes through a parent directory" $ do
      opts <- parseArgString cliParser "--experimental-binscan test/../test/App/Fossa/SBOM/testdata/fake-binscan-cli"
      config <- mergeOpts Nothing Nothing envVars opts
      projectName (sbomRevision config) `shouldBe'` "fake-binscan-cli"

    it' "should fail when the binary does not exist" $ do
      opts <- parseArgString cliParser "--experimental-binscan test/App/Fossa/SBOM/testdata/no-such-binary"
      expectFatal' $ mergeOpts Nothing Nothing envVars opts

  describe "SBOM Analyze with binscan" $ do
    currDir <- runIO getCurrentDir
    let revision = ProjectRevision "firmware" "1.2.3" Nothing Nothing
        config input cli =
          SBOMAnalyzeConfig
            { sbomBaseDir = BaseDir currDir
            , sbomApiOpts = Fixtures.apiOpts
            , sbomPath = SBOMFile input
            , sbomRebuild = DependencyRebuildReuseCache
            , sbomTeam = Nothing
            , sbomOutputJson = toFlag' False
            , sbomRevision = revision
            , debugDir = Nothing
            , severity = SevInfo
            , sbomBinscan = Just binscanDefaults{binscanCli = cli}
            }

    when runsShellScripts $ do
      it' "should upload the SBOM binscan builds" $ do
        GetApiOpts `alwaysReturns` Fixtures.apiOpts
        expectOrganization
        expectGetSignedUrl PackageRevision{packageName = "firmware", packageVersion = "1.2.3"}
        expectUploadArchive
        expectQueueSBOMBuild $ Archive "firmware" "1.2.3" Nothing Nothing

        analyzeInternal $ config "firmware.bin" fakeBinscanCli

      -- No request is expected in these: one to upload or to queue a build fails the test.
      it' "should fail without uploading when binscan stops at a limit" $
        expectFatal' . analyzeInternal $
          config "stopped-at-limit.bin" fakeBinscanCli

      it' "should fail without uploading when binscan fails" $
        expectFatal' . analyzeInternal $
          config "unreadable.bin" fakeBinscanCli

      it' "should fail without uploading when binscan prints something other than an SBOM" $
        expectFatal' . analyzeInternal $
          config "not-an-sbom.bin" fakeBinscanCli

    it' "should fail without uploading when binscan-cli cannot be run" $
      expectFatal' . analyzeInternal $
        config "firmware.bin" "test/App/Fossa/SBOM/testdata/no-such-binscan-cli"

    it' "should ask Locard only with --binscan-locard" $ do
      binscanArgs binscanDefaults "firmware.bin"
        `shouldBe'` ["--format", "cyclonedx", "--compact", "--max-seconds", "300", "--max-rss", "1610612736", "--", "firmware.bin"]
      binscanArgs binscanDefaults{binscanLocard = toFlag' True} "firmware.bin"
        `shouldBe'` ["--format", "cyclonedx", "--compact", "--max-seconds", "300", "--max-rss", "1610612736", "--locard", "--locard-timeout", "900", "--", "firmware.bin"]

    it' "should find the limit binscan stopped at" $ do
      binscanLimitHit
        ( Text.unlines
            [ "binscan: stopped early at a limit: time (300 s); results are partial"
            , "binscan: 1 part(s) of the input were not scanned: app.war: a limit was reached before this zip archive was opened (time (300 s))"
            ]
        )
        `shouldBe'` Just "time (300 s)"
      binscanLimitHit "binscan: stopped early at a limit: memory (1536 MB); results are partial\n" `shouldBe'` Just "memory (1536 MB)"

    it' "should not read another binscan warning as a limit" $ do
      binscanLimitHit "binscan: app.tar is a container image whose manifest or a layer cannot be read; it was not scanned\n"
        `shouldBe'` Nothing
      binscanLimitHit "binscan: the Locard lookup failed (LOCARD_TOKEN is not set); the findings below are binscan's own, with nothing from Locard\n"
        `shouldBe'` Nothing

envVars :: EnvVars
envVars =
  EnvVars
    { envApiKey = Just "api-key"
    , envConfigDebug = False
    , envTelemetryDebug = False
    , envTelemetryScope = Nothing
    , envDockerHost = Nothing
    , envCmdOverrides = mempty
    }

parses :: String -> Bool
parses = isJust . getParseResult . execParserPure (prefs mempty) (info cliParser mempty) . words

-- | A stand-in for binscan-cli: see the script for what it does with each file name.
fakeBinscanCli :: FilePath
fakeBinscanCli = "test/App/Fossa/SBOM/testdata/fake-binscan-cli"

-- | 'fakeBinscanCli' is a shell script, which Windows cannot run as a program.
runsShellScripts :: Bool
#ifdef mingw32_HOST_OS
runsShellScripts = False
#else
runsShellScripts = True
#endif

binscanDefaults :: BinscanSettings
binscanDefaults =
  BinscanSettings
    { binscanCli = "binscan-cli"
    , binscanMaxSeconds = 300
    , binscanMaxRssMb = 1536
    , binscanLocard = toFlag' False
    }

expectOrganization :: Has MockApi sig m => m ()
expectOrganization = GetOrganization `alwaysReturns` Fixtures.organization

expectUploadArchive :: Has MockApi sig m => m ()
expectUploadArchive = do
  UploadArchive Fixtures.signedUrl "test/App/Fossa/SBOM/testdata/sampleCycloneDX.json" `returnsOnceForAnyRequest` "success"

expectQueueSBOMBuild :: Has MockApi sig m => Archive -> m ()
expectQueueSBOMBuild archive =
  QueueSBOMBuild archive Nothing DependencyRebuildReuseCache `returnsOnce` ()

expectGetSignedUrl :: Has MockApi sig m => PackageRevision -> m ()
expectGetSignedUrl packageRevision = GetSignedUploadUrl SBOMUpload packageRevision `alwaysReturns` Fixtures.signedUrl
