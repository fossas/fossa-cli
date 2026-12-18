{-# LANGUAGE RecordWildCards #-}

-- | Hidden debugging/ops command: run the Gradle project-root discovery
-- ("Discovery.Roots.Walk") over a directory and print the discovered roots
-- to stdout as a JSON array. No uploads, no API calls, no .fossa.yml
-- dependency, no filtering. Registered in the private lane of
-- "App.Fossa.Main", so it does not appear in @fossa --help@.
module App.Fossa.Roots (
  rootsSubCommand,
  rootsToJson,
) where

import App.Fossa.Config.Roots (
  RootsCliOpts,
  RootsConfig (..),
  mkSubCommand,
 )
import App.Fossa.Subcommand (EffStack, SubCommand)
import App.Types (BaseDir (..))
import Control.Carrier.Reader (runReader)
import Data.Aeson (Value, object, toJSON, (.=))
import Data.Aeson.Extra (encodeJSONToText)
import Discovery.Filters (AllFilters)
import Discovery.Roots (ProjectRoot (..))
import Discovery.Roots.Walk (discoverRoots)
import Effect.Logger (logStdout)
import Path (toFilePath)
import Strategy.Gradle (GradleProject)

rootsSubCommand :: SubCommand RootsCliOpts RootsConfig
rootsSubCommand = mkSubCommand rootsMain

rootsMain :: RootsConfig -> EffStack ()
rootsMain RootsConfig{..} = do
  -- The EffStack has no Reader carrier, so the filters are supplied here.
  -- This command deliberately applies no filters: 'mempty' (AllFilters is
  -- monoidal) makes the walk visit every directory.
  roots <- runReader (mempty :: AllFilters) $ discoverRoots @GradleProject (unBaseDir baseDir)
  logStdout (encodeJSONToText (rootsToJson roots))

-- | Pure encoder: the roots as a JSON array of objects with the root's
-- directory, the owning strategy's project type (its ToJSON renders e.g.
-- "gradle"), and the marker file. Paths are plain strings: there are no
-- ToJSON instances for 'Path'. Kept effect-free so it is testable without
-- running any effects.
rootsToJson :: [ProjectRoot] -> Value
rootsToJson = toJSON . map rootObject

rootObject :: ProjectRoot -> Value
rootObject ProjectRoot{..} =
  object
    [ "dir" .= toFilePath rootDir
    , "strategy" .= rootStrategy
    , "marker" .= toFilePath rootMarker
    ]