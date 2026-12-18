{-# LANGUAGE RecordWildCards #-}

-- | CLI surface of the hidden roots debugging command. Follows the
-- "App.Fossa.Config.ListTargets" wiring convention: cli opts record,
-- config record, and the five 'SubCommand' pieces (name, info, parser,
-- config loader, option merge); the perform function is supplied by
-- 'mkSubCommand' as the constructor's sixth (partial) argument.
module App.Fossa.Config.Roots (
  mkSubCommand,
  RootsCliOpts,
  RootsConfig (..),
) where

import App.Fossa.Config.Common (
  CommonOpts (..),
  baseDirArg,
  collectBaseDir,
  commonOpts,
 )
import App.Fossa.Config.ConfigFile (ConfigFile, ConfigTelemetryScope (NoTelemetry))
import App.Fossa.Config.EnvironmentVars (EnvVars)
import App.Fossa.Subcommand (
  EffStack,
  GetCommonOpts (getCommonOpts),
  GetSeverity (getSeverity),
  SubCommand (SubCommand),
 )
import App.Types (BaseDir)
import Control.Effect.Diagnostics (Diagnostics)
import Control.Effect.Lift (Lift)
import Data.Aeson (ToJSON (toEncoding), defaultOptions, genericToEncoding)
import Effect.Logger (Has, Severity (SevDebug, SevInfo))
import Effect.ReadFS (ReadFS)
import GHC.Generics (Generic)
import Options.Applicative (InfoMod, Parser, progDescDoc)
import Style (formatStringToDoc)

mkSubCommand :: (RootsConfig -> EffStack ()) -> SubCommand RootsCliOpts RootsConfig
mkSubCommand = SubCommand "roots" rootsInfo parser loadConfig mergeOpts

-- | No config file is ever read: this command is a debugging/ops tool with
-- no .fossa.yml dependency.
loadConfig :: RootsCliOpts -> EffStack (Maybe ConfigFile)
loadConfig = const (pure Nothing)

rootsInfo :: InfoMod a
rootsInfo =
  progDescDoc $
    formatStringToDoc
      "Print the project roots discovered under a directory as a JSON array. Roots come only from the strategies that declare roots detection; every other strategy never emits roots. The walk prunes the default non-production paths (tests/, vendor/, node_modules/) and warns on stderr about unreadable subtrees it skips, so the JSON alone does not prove completeness."

parser :: Parser RootsCliOpts
parser =
  RootsCliOpts
    <$> commonOpts
    <*> baseDirArg

mergeOpts ::
  ( Has Diagnostics sig m
  , Has (Lift IO) sig m
  , Has ReadFS sig m
  ) =>
  Maybe FilePath ->
  Maybe ConfigFile ->
  EnvVars ->
  RootsCliOpts ->
  m RootsConfig
mergeOpts _ _ _envvars RootsCliOpts{..} = RootsConfig <$> collectBaseDir cliBaseDir

data RootsCliOpts = RootsCliOpts
  { commons :: CommonOpts
  , cliBaseDir :: FilePath
  }

instance GetSeverity RootsCliOpts where
  getSeverity RootsCliOpts{commons = CommonOpts{optDebug}} = if optDebug then SevDebug else SevInfo

instance GetCommonOpts RootsCliOpts where
  -- Force the telemetry scope to NoTelemetry at the command-line precedence
  -- slot ("App.Fossa.Subcommand" 'mergeAndRun' feeds getCommonOpts to
  -- "App.Fossa.Config.Common" 'collectTelemetrySink', which always fires
  -- trackConfig): without this, an API key in the environment collects an
  -- endpoint telemetry sink and this command's config record is uploaded.
  -- The no-upload contract overrides the env/config scopes and the
  -- --with-telemetry-scope flag; with no sink collected, the machinery's
  -- telemetry events are discarded at teardown.
  getCommonOpts RootsCliOpts{commons} = Just commons{optTelemetry = Just NoTelemetry}

newtype RootsConfig = RootsConfig
  { baseDir :: BaseDir
  }
  deriving (Show, Generic)

instance ToJSON RootsConfig where
  toEncoding = genericToEncoding defaultOptions
