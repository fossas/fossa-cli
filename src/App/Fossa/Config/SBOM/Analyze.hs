{-# LANGUAGE RecordWildCards #-}

module App.Fossa.Config.SBOM.Analyze (
  NoUpload (..),
  JsonOutput (..),
  SBOMAnalyzeConfig (..),
  BinscanSettings (..),
  BinscanLocard (..),
  SBOMAnalyzeOptions (..),
  SBOMScanDestination (..),
  cliParser,
  mergeOpts,
  subcommand,
) where

import App.Fossa.Config.Common (
  CacheAction (..),
  CommonOpts (..),
  collectApiOpts,
  collectRevisionOverride,
  commonOpts,
  validateExists,
 )
import App.Fossa.Config.ConfigFile
import App.Fossa.Config.EnvironmentVars (EnvVars)
import App.Fossa.Config.SBOM.Common (SBOMFile (..), getProjectRevision, sbomFileArg)
import App.Fossa.Subcommand (GetSeverity, getSeverity)
import App.Types (
  BaseDir (BaseDir),
  DependencyRebuild (..),
  OverrideProject (OverrideProject),
  ProjectRevision,
 )
import Control.Applicative (optional)
import Control.Effect.Diagnostics (Diagnostics, Has)
import Control.Effect.Lift (Lift, sendIO)
import Control.Monad (mfilter)
import Data.Aeson (ToJSON, defaultOptions, genericToEncoding)
import Data.Aeson.Types (ToJSON (toEncoding))
import Data.Flag (Flag, flagOpt, fromFlag)
import Data.Maybe (fromMaybe)
import Data.String.Conversion (toString, toText)
import Data.Text (Text)
import Effect.Logger (Severity (SevDebug, SevInfo), vsep)
import Effect.ReadFS (ReadFS, getCurrentDir)
import Fossa.API.Types (ApiOpts)
import GHC.Generics (Generic)
import Options.Applicative (CommandFields, Mod, Parser, ReadM, command, eitherReader, flag', helpDoc, info, long, option, short, value)
import Options.Applicative.Builder (progDescDoc, strOption)
import Prettyprinter (Doc, pretty)
import Prettyprinter.Render.Terminal (AnsiStyle)
import Style (applyFossaStyle, boldItalicized, formatDoc, formatStringToDoc, stringToHelpDoc)
import System.Environment (lookupEnv)
import System.FilePath (dropTrailingPathSeparator)
import Text.Read (readMaybe)

data NoUpload = NoUpload
data JsonOutput = JsonOutput deriving (Generic)
data SBOMScanDestination
  = SBOMUploadScan ApiOpts
  | SBOMOutputStdout
  deriving (Eq, Ord, Show, Generic)

instance ToJSON SBOMScanDestination where
  toEncoding = genericToEncoding defaultOptions

data SBOMAnalyzeConfig = SBOMAnalyzeConfig
  { sbomBaseDir :: BaseDir
  , sbomApiOpts :: ApiOpts
  , sbomPath :: SBOMFile
  , sbomRebuild :: DependencyRebuild
  , sbomTeam :: Maybe Text
  , sbomOutputJson :: Flag JsonOutput
  , sbomRevision :: ProjectRevision
  , debugDir :: Maybe FilePath
  , severity :: Severity
  , sbomBinscan :: Maybe BinscanSettings
  }
  deriving (Eq, Ord, Show, Generic)

instance ToJSON SBOMAnalyzeConfig where
  toEncoding = genericToEncoding defaultOptions

-- | The argument is a binary, not an SBOM: binscan builds the SBOM on this machine and only
-- that SBOM goes to FOSSA. The binary itself leaves the machine only with 'BinscanLocard'.
data BinscanSettings = BinscanSettings
  { binscanCli :: FilePath
  , binscanMaxSeconds :: Int
  , binscanMaxRssMb :: Int
  , binscanLocard :: Flag BinscanLocard
  }
  deriving (Eq, Ord, Show, Generic)

instance ToJSON BinscanSettings where
  toEncoding = genericToEncoding defaultOptions

data BinscanLocard = BinscanLocard deriving (Generic)

data SBOMAnalyzeOptions = SBOMAnalyzeOptions
  { analyzeCommons :: App.Fossa.Config.Common.CommonOpts
  , team :: Maybe Text
  , forceRescan :: Flag ForceRescan
  , jsonOutput :: Flag JsonOutput
  , sbomFile :: SBOMFile
  , binscanOpts :: Maybe BinscanSettings
  }

instance GetSeverity SBOMAnalyzeOptions where
  getSeverity SBOMAnalyzeOptions{analyzeCommons = App.Fossa.Config.Common.CommonOpts{optDebug}} = if optDebug then SevDebug else SevInfo

subcommand :: (SBOMAnalyzeOptions -> a) -> Mod CommandFields a
subcommand f =
  command
    "analyze"
    ( info (f <$> cliParser) $
        progDescDoc (formatStringToDoc "Upload and analyze an SBOM file in FOSSA")
    )

data ForceRescan = ForceRescan deriving (Generic)

cliParser :: Parser SBOMAnalyzeOptions
cliParser =
  SBOMAnalyzeOptions
    <$> App.Fossa.Config.Common.commonOpts
    <*> optional (strOption (applyFossaStyle <> long "team" <> short 'T' <> stringToHelpDoc "This SBOM's team inside your organization"))
    <*> flagOpt ForceRescan (applyFossaStyle <> long "force-rescan" <> stringToHelpDoc "Force sbom file to be rescanned even if the revision has been previously analyzed by FOSSA.")
    <*> flagOpt JsonOutput (applyFossaStyle <> long "json" <> stringToHelpDoc "Output project metadata as JSON to the console. This is useful for communicating with the FOSSA API.")
    <*> sbomFileArg
    <*> optional binscanParser

-- | The limits and the Locard switch parse only next to @--experimental-binscan@. Alone they
-- would be dropped, and the binary uploaded to FOSSA as if it were an SBOM.
binscanParser :: Parser BinscanSettings
binscanParser =
  settings
    <$ flag' () (applyFossaStyle <> long "experimental-binscan" <> stringToHelpDoc "Treat the argument as a binary, or a directory of binaries, instead of an SBOM: binscan builds the SBOM on this machine, and only that SBOM is uploaded to FOSSA. Needs `binscan-cli` on PATH, or its location in the BINSCAN_CLI environment variable.")
    <*> limit "binscan-max-seconds" 300 "Fail if binscan is still scanning after this many seconds"
    <*> limit "binscan-max-rss-mb" 1536 "Fail if binscan needs more than this many megabytes of memory"
    <*> flagOpt BinscanLocard (applyFossaStyle <> long "binscan-locard" <> stringToHelpDoc "Also have Locard, a FOSSA service, identify the components binscan cannot. This uploads the binary to Locard. Without this flag, the binary never leaves this machine. Locard credentials are read from the environment (LOCARD_URL, LOCARD_TOKEN, LOCARD_TENANT).")
  where
    settings :: Int -> Int -> Flag BinscanLocard -> BinscanSettings
    settings maxSeconds maxRssMb locard =
      BinscanSettings
        { binscanCli = "binscan-cli"
        , binscanMaxSeconds = maxSeconds
        , binscanMaxRssMb = maxRssMb
        , binscanLocard = locard
        }

    limit :: String -> Int -> Doc AnsiStyle -> Parser Int
    limit name def description =
      option limitValue $
        applyFossaStyle
          <> long name
          <> value def
          <> helpDoc (Just . formatDoc $ vsep [description, boldItalicized "Default: " <> pretty def])

    -- The upper bound keeps a limit clear of overflow once it is in microseconds or bytes.
    limitValue :: ReadM Int
    limitValue = eitherReader $ \arg ->
      maybe (Left $ "expected a number from 1 to 1000000, but got: " <> arg) (Right . fromInteger)
        . mfilter (\n -> n >= 1 && n <= 1000000)
        $ readMaybe arg

mergeOpts ::
  ( Has Diagnostics sig m
  , Has ReadFS sig m
  , Has (Lift IO) sig m
  ) =>
  Maybe FilePath ->
  Maybe ConfigFile ->
  EnvVars ->
  SBOMAnalyzeOptions ->
  m SBOMAnalyzeConfig
mergeOpts maybeDebugDir cfgfile envvars cliOpts@SBOMAnalyzeOptions{..} = do
  baseDir <- getCurrentDir
  (fileLoc, binscan) <- case binscanOpts of
    Nothing -> pure (sbomFile, Nothing)
    Just settings -> do
      -- binscan takes a file or a directory at any path, such as @.@ or @../out/firmware.bin@.
      -- The project name is read off the end of the path, so a directory loses its separator.
      input <- validateExists . toString $ unSBOMFile sbomFile
      cli <- sendIO $ lookupEnv "BINSCAN_CLI"
      pure
        ( SBOMFile . toText . dropTrailingPathSeparator . toString $ toText input
        , Just settings{binscanCli = fromMaybe (binscanCli settings) $ mfilter (not . null) cli}
        )
  let severity = getSeverity cliOpts

      revOverride =
        collectRevisionOverride cfgfile $
          OverrideProject
            (optProjectName analyzeCommons)
            (optProjectRevision analyzeCommons)
            (Nothing)

      forceRescans = if fromFlag ForceRescan forceRescan then DependencyRebuildInvalidateCache else DependencyRebuildReuseCache
  apiOpts <- App.Fossa.Config.Common.collectApiOpts cfgfile envvars analyzeCommons
  revision <- getProjectRevision fileLoc revOverride WriteOnly
  pure $
    SBOMAnalyzeConfig
      { sbomBaseDir = (BaseDir baseDir)
      , sbomApiOpts = apiOpts
      , sbomPath = fileLoc
      , severity = severity
      , sbomRebuild = forceRescans
      , sbomTeam = team
      , sbomOutputJson = jsonOutput
      , sbomRevision = revision
      , debugDir = maybeDebugDir
      , sbomBinscan = binscan
      }
