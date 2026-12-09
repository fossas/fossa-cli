{-# LANGUAGE TemplateHaskell #-}

module App.Fossa.SBOM.Analyze (
  analyze,
  analyzeInternal,
  -- Also exported for testing.
  binscanArgs,
  binscanLimitHit,
) where

import App.Fossa.API.BuildLink (getFossaBuildUrl)
import App.Fossa.Analyze.Upload (buildProjectSummary)
import App.Fossa.Config.SBOM
import App.Fossa.Config.SBOM.Analyze (BinscanLocard (BinscanLocard), BinscanSettings (..), JsonOutput (JsonOutput))
import App.Fossa.PreflightChecks (PreflightCommandChecks (..), preflightChecks)
import App.Types (ComponentUploadFileType (..), ProjectMetadata (..), ProjectRevision (..))
import Control.Carrier.Debug (Debug)
import Control.Carrier.Diagnostics qualified as Diag
import Control.Carrier.FossaApiClient (runFossaApiClient)
import Control.Carrier.StickyLogger (StickyLogger, logSticky, runStickyLogger)
import Control.Carrier.Telemetry.Types (CountableCliFeature (SBOMAnalyzeUsage))
import Control.Effect.FossaApiClient (FossaApiClient, PackageRevision (PackageRevision), getOrganization, getSignedUploadUrl, queueSBOMBuild, uploadArchive)
import Control.Effect.Lift
import Control.Effect.Path (withSystemTempDir)
import Control.Effect.Telemetry (Telemetry, trackUsage)
import Control.Exception (IOException, bracket, try)
import Control.Monad (void, when)
import Control.Timeout (timeoutIO)
import Data.Aeson (FromJSON (parseJSON), withObject, (.:))
import Data.Aeson qualified as Aeson
import Data.Flag (fromFlag)
import Data.Foldable (asum, for_, traverse_)
import Data.String.Conversion (ConvertUtf8 (..), toString, toText)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Void (Void)
import Effect.Logger (Logger, logDebug, logInfo, logStdout, logWarn)
import Effect.ReadFS (ReadFS, readContentsBS, readContentsText)
import Fossa.API.Types
import Path (Abs, Dir, File, Path, Rel, mkRelFile, toFilePath, (</>))
import Prettyprinter (Pretty (pretty))
import Srclib.Types (Locator (..))
import System.Exit (ExitCode (..))
import System.IO (IOMode (WriteMode), withFile)
import System.Process.Typed (proc, setStderr, setStdout, startProcess, stopProcess, useHandleOpen, waitExitCode)
import Text.Megaparsec (Parsec, anySingle, chunk, parseMaybe, skipManyTill, takeRest, takeWhile1P)

analyze ::
  ( Has Diag.Diagnostics sig m
  , Has (Lift IO) sig m
  , Has Logger sig m
  , Has Debug sig m
  , Has Telemetry sig m
  , Has ReadFS sig m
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
  , Has ReadFS sig m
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
  , Has ReadFS sig m
  ) =>
  SBOMAnalyzeConfig ->
  m ()
uploadSBOM config = withSBOMFile config $ \path -> do
  let revision = sbomRevision config
  signedURL <- getSignedUploadUrl SBOMUpload $ PackageRevision (projectName revision) (projectRevision revision)

  logSticky $ "Uploading '" <> (projectName revision) <> "' to secure S3 bucket"
  res <- uploadArchive signedURL path
  logDebug . pretty $ (decodeUtf8 @Text res)

  pure ()

-- | Runs @upload@ on the file to send to FOSSA: the SBOM named on the command line or,
-- with binscan, the SBOM it builds from the binary named there.
withSBOMFile ::
  ( Has StickyLogger sig m
  , Has Logger sig m
  , Has (Lift IO) sig m
  , Has Diag.Diagnostics sig m
  , Has ReadFS sig m
  ) =>
  SBOMAnalyzeConfig ->
  (FilePath -> m a) ->
  m a
withSBOMFile config upload = case sbomBinscan config of
  Nothing -> upload given
  Just settings -> withSystemTempDir "fossa-binscan" $ \dir -> do
    runBinscan settings given dir
    upload . toFilePath $ dir </> binscanSBOM
  where
    given :: FilePath
    given = toString . unSBOMFile $ sbomPath config

-- | Where 'runBinscan' leaves the SBOM, and what binscan wrote to stderr.
binscanSBOM, binscanNotices :: Path Rel File
binscanSBOM = $(mkRelFile "binscan.cdx.json")
binscanNotices = $(mkRelFile "binscan.stderr")

-- | Builds the CycloneDX SBOM of @input@ in @dir@ with binscan.
--
-- binscan stops opening archives once it is past @--max-seconds@ or @--max-rss@, so the
-- timeout here only ends a run that is stuck. Its output goes to files, not pipes: a pipe
-- stays open for as long as any child of binscan lives, and reading one to its end would
-- keep fossa waiting on a run it has already stopped.
runBinscan ::
  ( Has StickyLogger sig m
  , Has Logger sig m
  , Has (Lift IO) sig m
  , Has Diag.Diagnostics sig m
  , Has ReadFS sig m
  ) =>
  BinscanSettings ->
  FilePath ->
  Path Abs Dir ->
  m ()
runBinscan settings input dir = do
  logSticky $ "Building the SBOM of '" <> toText input <> "' with binscan"
  when useLocard . logInfo . pretty $ "binscan uploads the binaries in '" <> toText input <> "' to Locard (--binscan-locard)"
  result <- sendIO $
    withFile (toFilePath $ dir </> binscanSBOM) WriteMode $ \out ->
      withFile (toFilePath $ dir </> binscanNotices) WriteMode $ \err ->
        try @IOException $
          bracket
            (startProcess . setStdout (useHandleOpen out) . setStderr (useHandleOpen err) $ proc (binscanCli settings) (binscanArgs settings input))
            -- A binscan that ignores the signal to stop is left running, not waited on.
            (timeoutIO 10 . stopProcess)
            (timeoutIO backstopSeconds . waitExitCode)
  case result of
    Left err ->
      Diag.errHelp ("binscan-cli must be on PATH, or BINSCAN_CLI must name the program to run" :: Text)
        . Diag.fatalText
        $ "Could not run `" <> toText (binscanCli settings) <> "`: " <> toText (show err)
    Right exit -> do
      notices <- readContentsText $ dir </> binscanNotices
      case exit of
        Just (ExitFailure code) -> Diag.fatalText $ "binscan failed with exit code " <> toText (show code) <> ":\n" <> Text.strip notices
        Just ExitSuccess -> do
          traverse_ (logWarn . pretty) $ Text.lines notices
          for_ (binscanLimitHit notices) $ \limit ->
            Diag.errHelp ("--binscan-max-seconds and --binscan-max-rss-mb raise the time and memory limits" :: Text)
              . Diag.fatalText
              $ "binscan stopped at a limit before it read the whole input: " <> limit
          sbom <- readContentsBS $ dir </> binscanSBOM
          case Aeson.eitherDecodeStrict sbom of
            Right (BomFormat "CycloneDX") -> pure ()
            _ -> Diag.fatalText $ "`" <> toText (binscanCli settings) <> "` did not print a CycloneDX SBOM"
        Nothing -> do
          traverse_ (logWarn . pretty) $ Text.lines notices
          Diag.errHelp ("--binscan-max-seconds gives binscan more time" :: Text)
            . Diag.fatalText
            $ "binscan did not finish within " <> toText (show backstopSeconds) <> " seconds"
  where
    useLocard :: Bool
    useLocard = fromFlag BinscanLocard $ binscanLocard settings

    backstopSeconds :: Int
    backstopSeconds = binscanMaxSeconds settings + 30 + (if useLocard then locardSeconds else 0)

-- | How long binscan waits for Locard once its own scan is done. It is passed to binscan
-- rather than left to its default, so that the backstop in 'runBinscan' can allow for it.
locardSeconds :: Int
locardSeconds = 900

-- | Locard is asked only with 'BinscanLocard': without @--locard@, binscan makes no request.
binscanArgs :: BinscanSettings -> FilePath -> [String]
binscanArgs settings input =
  ["--format", "cyclonedx", "--compact"]
    <> ["--max-seconds", show $ binscanMaxSeconds settings]
    <> ["--max-rss", show $ binscanMaxRssMb settings * 1024 * 1024]
    <> (if fromFlag BinscanLocard (binscanLocard settings) then ["--locard", "--locard-timeout", show locardSeconds] else [])
    <> ["--", input]

-- | The limit binscan stopped at, if a line of its stderr says it stopped at one. binscan
-- still exits 0 then, with an SBOM of what it had read:
--
-- > binscan: stopped early at a limit: time (300 s); results are partial
binscanLimitHit :: Text -> Maybe Text
binscanLimitHit = asum . fmap (parseMaybe notice) . Text.lines
  where
    notice :: Parsec Void Text Text
    notice = skipManyTill anySingle (chunk "stopped early at a limit: ") *> takeWhile1P (Just "limit") (/= ';') <* takeRest

-- | The field that tells a CycloneDX SBOM from anything else a program may print.
newtype BomFormat = BomFormat Text

instance FromJSON BomFormat where
  parseJSON = withObject "SBOM" $ \sbom -> BomFormat <$> sbom .: "bomFormat"
