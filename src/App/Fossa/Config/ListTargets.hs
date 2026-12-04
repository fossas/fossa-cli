{-# LANGUAGE RecordWildCards #-}

module App.Fossa.Config.ListTargets (
  mkSubCommand,
  ListTargetsCliOpts,
  ListTargetsConfig (..),
  ListTargetOutputFormat (..),
) where

import App.Fossa.Config.Analyze (
  StrategyConfig (StrategyConfig),
  UseGitBackedCargoLocators (UseGitBackedCargoLocators),
  WithoutDefaultFilters,
 )
import App.Fossa.Config.Common (
  CommonOpts (..),
  baseDirArg,
  collectBaseDir,
  commonOpts,
 )
import App.Fossa.Config.ConfigFile (
  ConfigFile (configExperimental),
  ExperimentalConfigs (gradle),
  ExperimentalGradleConfigs (gradleConfigsOnly),
  resolveLocalConfigFile,
 )
import App.Fossa.Config.EnvironmentVars (EnvVars)
import App.Fossa.Subcommand (EffStack, GetCommonOpts (getCommonOpts), GetSeverity (getSeverity), SubCommand (SubCommand))
import App.Types (BaseDir)
import Control.Effect.Diagnostics (Diagnostics)
import Control.Effect.Lift (Lift)
import Data.Aeson (ToJSON (toEncoding), defaultOptions, genericToEncoding)
import Data.Flag (Flag, toFlag')
import Data.Maybe (fromMaybe)
import Data.String.Conversion (toText)
import Data.Text (strip, toLower)
import Effect.Logger (Has, Logger, Severity (SevDebug, SevInfo), vsep)
import Effect.ReadFS (ReadFS)
import GHC.Generics (Generic)
import Options.Applicative (InfoMod, Parser, ReadM, eitherReader, helpDoc, long, option, optional, progDescDoc, switch)
import Prettyprinter (Doc)
import Prettyprinter.Render.Terminal (AnsiStyle, Color (Green))
import Style (applyFossaStyle, boldItalicized, coloredBoldItalicized, formatDoc, formatStringToDoc)

data ListTargetOutputFormat
  = Legacy
  | NdJSON
  | Text
  deriving (Eq, Ord, Show, Generic)

instance ToJSON ListTargetOutputFormat where
  toEncoding = genericToEncoding defaultOptions

parseListTargetOutput :: ReadM ListTargetOutputFormat
parseListTargetOutput = eitherReader $ \scope ->
  case toLower . strip . toText $ scope of
    "legacy" -> Right Legacy
    "ndjson" -> Right NdJSON
    "text" -> Right Text
    _ -> Left "Failed to parse format, expected one of: legacy, ndjson, or text"

mkSubCommand :: (ListTargetsConfig -> EffStack ()) -> SubCommand ListTargetsCliOpts ListTargetsConfig
mkSubCommand = SubCommand "list-targets" listTargetsInfo parser loadConfig mergeOpts

loadConfig ::
  ( Has Diagnostics sig m
  , Has (Lift IO) sig m
  , Has ReadFS sig m
  , Has Logger sig m
  ) =>
  ListTargetsCliOpts ->
  m (Maybe ConfigFile)
loadConfig = resolveLocalConfigFile . optConfig . commons

listTargetsInfo :: InfoMod a
listTargetsInfo = progDescDoc $ formatStringToDoc "List available analysis-targets in a directory (projects and sub-projects)"

parser :: Parser ListTargetsCliOpts
parser =
  ListTargetsCliOpts
    <$> commonOpts
    <*> baseDirArg
    <*> optional
      ( option
          parseListTargetOutput
          ( applyFossaStyle
              <> long "format"
              <> helpDoc listTargetsFormatHelp
          )
      )
    <*> switch
      ( long "with-default-filters"
          <> helpDoc withDefaultFiltersHelp
      )
  where
    withDefaultFiltersHelp :: Maybe (Doc AnsiStyle)
    withDefaultFiltersHelp =
      Just . formatDoc $
        vsep
          [ boldItalicized "Exclude directories like " <> coloredBoldItalicized Green "node_modules/" <> boldItalicized ", " <> coloredBoldItalicized Green "vendor/" <> boldItalicized " and " <> coloredBoldItalicized Green "test/" <> boldItalicized " from the listing, matching what"
          , boldItalicized "fossa analyze" <> boldItalicized " would analyze by default. Default: " <> coloredBoldItalicized Green "false"
          ]
    listTargetsFormatHelp :: Maybe (Doc AnsiStyle)
    listTargetsFormatHelp =
      Just . formatDoc $
        vsep
          [ boldItalicized "Formats: " <> coloredBoldItalicized Green "legacy" <> boldItalicized "|" <> coloredBoldItalicized Green "ndjson" <> boldItalicized "|" <> coloredBoldItalicized Green "text"
          , boldItalicized "Default: " <> coloredBoldItalicized Green "legacy"
          ]

mergeOpts ::
  ( Has Diagnostics sig m
  , Has (Lift IO) sig m
  , Has ReadFS sig m
  ) =>
  Maybe FilePath ->
  Maybe ConfigFile ->
  EnvVars ->
  ListTargetsCliOpts ->
  m ListTargetsConfig
mergeOpts _ cfgfile _envvars ListTargetsCliOpts{..} = do
  let basedir = collectBaseDir cliBaseDir
      strategyPrefs = collectStrategyConfig cfgfile
      outputFmt = fromMaybe Legacy cliListTargetOutputFormat

  ListTargetsConfig
    <$> basedir
    <*> pure strategyPrefs
    <*> pure outputFmt
    <*> pure (toFlag' (not cliWithDefaultFilters))

collectStrategyConfig :: Maybe ConfigFile -> StrategyConfig
collectStrategyConfig maybeCfg =
  StrategyConfig
    ( fmap
        gradleConfigsOnly
        (maybeCfg >>= configExperimental >>= gradle)
    )
    False -- This should be ok because discovery has no impact on whether, analysis includes path dependency or not!
    (UseGitBackedCargoLocators True) -- Default to git-backed cargo locators when no org info is available
    False -- Go binary analysis is opt-in; listing its targets would imply it runs by default
    Nothing -- uv dependency groups don't change which targets are found

data ListTargetsCliOpts = ListTargetsCliOpts
  { commons :: CommonOpts
  , cliBaseDir :: FilePath
  , cliListTargetOutputFormat :: Maybe ListTargetOutputFormat
  , cliWithDefaultFilters :: Bool
  }

instance GetSeverity ListTargetsCliOpts where
  getSeverity ListTargetsCliOpts{commons = CommonOpts{optDebug}} = if optDebug then SevDebug else SevInfo

instance GetCommonOpts ListTargetsCliOpts where
  getCommonOpts ListTargetsCliOpts{commons} = Just commons

data ListTargetsConfig = ListTargetsConfig
  { baseDir :: BaseDir
  , strategyConfig :: StrategyConfig
  , listTargetOutputFormat :: ListTargetOutputFormat
  , withoutDefaultFilters :: Flag WithoutDefaultFilters
  }
  deriving (Show, Generic)

instance ToJSON ListTargetsConfig where
  toEncoding = genericToEncoding defaultOptions
