{-# LANGUAGE RecordWildCards #-}

module App.Fossa.Config.SBOM.Analyze (
  NoUpload (..),
  JsonOutput (..),
  SBOMAnalyzeConfig (..),
  BinscanSettings (..),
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
 )
import App.Fossa.Config.ConfigFile
import App.Fossa.Config.EnvironmentVars (EnvVars)
import App.Fossa.Config.SBOM.Common (SBOMFile, getProjectRevision, sbomFileArg)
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
import Data.Aeson (ToJSON, defaultOptions, genericToEncoding)
import Data.Aeson.Types (ToJSON (toEncoding))
import Data.Flag (Flag, flagOpt, fromFlag)
import Data.Text (Text)
import Effect.Logger (Severity (SevDebug, SevInfo))
import Effect.ReadFS (ReadFS, getCurrentDir)
import Fossa.API.Types (ApiOpts)
import GHC.Generics (Generic)
import System.Environment (lookupEnv)
import Data.Maybe (fromMaybe)
import Options.Applicative (CommandFields, Mod, Parser, auto, command, info, long, option, short)
import Options.Applicative.Builder (progDescDoc, strOption)
import Style (applyFossaStyle, formatStringToDoc, stringToHelpDoc)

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

-- | Experimental (hack week): the argument is a binary, not an SBOM. binscan builds the SBOM locally, inside
-- hard time and memory limits, so the binary itself never leaves the machine.
data BinscanSettings = BinscanSettings
  { binscanCli :: FilePath
  , binscanMaxSeconds :: Int
  , binscanMaxRssMb :: Int
  }
  deriving (Eq, Ord, Show, Generic)

instance ToJSON BinscanSettings where
  toEncoding = genericToEncoding defaultOptions

data ExperimentalBinscan = ExperimentalBinscan deriving (Generic)

data SBOMAnalyzeOptions = SBOMAnalyzeOptions
  { analyzeCommons :: App.Fossa.Config.Common.CommonOpts
  , team :: Maybe Text
  , forceRescan :: Flag ForceRescan
  , jsonOutput :: Flag JsonOutput
  , sbomFile :: SBOMFile
  , experimentalBinscan :: Flag ExperimentalBinscan
  , binscanSeconds :: Maybe Int
  , binscanRssMb :: Maybe Int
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
    <*> flagOpt ExperimentalBinscan (applyFossaStyle <> long "experimental-binscan" <> stringToHelpDoc "Treat the argument as a binary: build its SBOM locally with binscan (BINSCAN_CLI, default binscan-cli on PATH) inside hard limits, then upload that SBOM")
    <*> optional (option auto (applyFossaStyle <> long "binscan-max-seconds" <> stringToHelpDoc "binscan's wall-clock limit (default 300)"))
    <*> optional (option auto (applyFossaStyle <> long "binscan-max-rss-mb" <> stringToHelpDoc "binscan's memory limit in MB (default 1536)"))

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
  let severity = getSeverity cliOpts
      fileLoc = sbomFile

      revOverride =
        collectRevisionOverride cfgfile $
          OverrideProject
            (optProjectName analyzeCommons)
            (optProjectRevision analyzeCommons)
            (Nothing)

      forceRescans = if fromFlag ForceRescan forceRescan then DependencyRebuildInvalidateCache else DependencyRebuildReuseCache
  apiOpts <- App.Fossa.Config.Common.collectApiOpts cfgfile envvars analyzeCommons
  revision <- getProjectRevision fileLoc revOverride WriteOnly
  cli <- sendIO $ lookupEnv "BINSCAN_CLI"
  let binscan =
        if fromFlag ExperimentalBinscan experimentalBinscan
          then Just $ BinscanSettings (fromMaybe "binscan-cli" cli) (fromMaybe 300 binscanSeconds) (fromMaybe 1536 binscanRssMb)
          else Nothing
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
