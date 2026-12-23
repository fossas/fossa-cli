{-# LANGUAGE OverloadedRecordDot #-}

module App.Fossa.Config.ReleaseGroup.Report (
  ReportConfig (..),
  ReportOpts (..),
  subcommand,
  mergeOpts,
) where

import App.Fossa.Config.Common (configFileOpt, defaultTimeoutDuration)
import App.Fossa.Config.ConfigFile (ConfigFile, configReleaseGroupRelease, configReleaseGroupTitle)
import App.Fossa.Config.EnvironmentVars (EnvVars)
import App.Fossa.Config.ReleaseGroup.Common qualified as Common
import App.Fossa.Config.Report (ReportOutputFormat, reportTypeArg, styledReportOutputFormats, validateOutputFormat)
import Control.Effect.Diagnostics (Diagnostics, Has)
import Control.Timeout (Duration (Seconds))
import Data.Aeson (ToJSON, defaultOptions, genericToEncoding, toEncoding)
import Data.Text (Text)
import Effect.Logger (vsep)
import Fossa.API.Types (ApiOpts)
import GHC.Generics (Generic)
import Options.Applicative (
  CommandFields,
  InfoMod,
  Mod,
  Parser,
  auto,
  command,
  info,
  long,
  option,
  optional,
  strOption,
 )
import Options.Applicative.Builder (helpDoc, progDescDoc)
import Prettyprinter (Doc)
import Prettyprinter.Render.Terminal (AnsiStyle)
import Style (applyFossaStyle, boldItalicized, formatDoc, stringToHelpDoc)

reportInfo :: InfoMod a
reportInfo = progDescDoc . Just . formatDoc $ vsep ["Generate a report for a FOSSA release group release and print it to stdout", "Currently available reports: attribution"]

subcommand :: (ReportOpts -> a) -> Mod CommandFields a
subcommand f = command "report" $ info (f <$> cliParser) reportInfo

data ReportConfig = ReportConfig
  { apiOpts :: ApiOpts
  , releaseGroupTitle :: Text
  , releaseGroupReleaseTitle :: Text
  , outputFormat :: ReportOutputFormat
  , timeoutDuration :: Duration
  }
  deriving (Eq, Ord, Show, Generic)

instance ToJSON ReportConfig where
  toEncoding = genericToEncoding defaultOptions

data ReportOpts = ReportOpts
  { releaseGroupCommon :: Common.ReleaseGroupCommonOpts
  , configOpts :: Maybe FilePath
  , titleOpts :: Maybe Text
  , releaseOpts :: Maybe Text
  , formatOpts :: Maybe String
  , timeoutOpts :: Maybe Int
  }
  deriving (Eq, Ord, Show, Generic)

cliParser :: Parser ReportOpts
cliParser =
  ReportOpts
    <$> Common.releaseGroupCommonOpts
    <*> configFileOpt
    <*> optional Common.releaseGroupTitleOpts
    <*> optional Common.releaseGroupReleaseTitleOpts
    <*> optional (strOption (applyFossaStyle <> long "format" <> helpDoc formatHelp))
    <*> optional (option auto (applyFossaStyle <> long "timeout" <> stringToHelpDoc "Duration to wait for the scans and the report (in seconds)"))
    -- There's only one report type, so nothing needs its value.
    <* reportTypeArg
  where
    formatHelp :: Maybe (Doc AnsiStyle)
    formatHelp = Just . formatDoc $ vsep ["Output the report in the specified format", boldItalicized "Formats: " <> styledReportOutputFormats]

mergeOpts ::
  (Has Diagnostics sig m) =>
  Maybe FilePath ->
  Maybe ConfigFile ->
  EnvVars ->
  ReportOpts ->
  m ReportConfig
mergeOpts _ maybeConfig envVars opts = do
  apiOpts <- Common.collectApiOpts maybeConfig envVars opts.releaseGroupCommon
  title <- Common.mergeReleaseGroupTitle opts.titleOpts $ Common.extractReleaseGroupConfigValue maybeConfig configReleaseGroupTitle
  release <- Common.mergeReleaseGroupRelease opts.releaseOpts $ Common.extractReleaseGroupConfigValue maybeConfig configReleaseGroupRelease
  format <- validateOutputFormat False opts.formatOpts
  pure
    ReportConfig
      { apiOpts = apiOpts
      , releaseGroupTitle = title
      , releaseGroupReleaseTitle = release
      , outputFormat = format
      , timeoutDuration = maybe defaultTimeoutDuration Seconds opts.timeoutOpts
      }
