{-# LANGUAGE TemplateHaskell #-}

module App.Fossa.Config.Utils (
  parseArgString,
  itShouldLoadFromTheConfiguredBaseDir,
  itShouldFailWhenLabelsExceedFive,
  fixtureDir,
  withEmptySystemTempDir,
  shouldBeRevisionWithoutWarnings,
) where

import App.Fossa.Config.Analyze (AnalyzeCliOpts, mergeOpts)
import App.Fossa.Config.ConfigFile (ConfigFile (..), OrgWideCustomLicenseConfigPolicy (..))
import App.Fossa.Config.EnvironmentVars (EnvVars (EnvVars))
import App.Types (ProjectRevision (projectRevision))
import Control.Effect.Lift (Lift, sendIO)
import Control.Exception (bracket)
import Data.Flag ()
import Data.Foldable (traverse_)
import Diag.Result (Result (Failure, Success))
import Options.Applicative (Parser, execParserPure, getParseResult, handleParseResult, header, info, prefs)
import Path (Abs, Dir, File, Path, Rel, mkRelDir, mkRelFile, toFilePath, (</>))
import System.Environment (lookupEnv, setEnv, unsetEnv)
import Test.Effect (EffectStack, expectFatal', expectationFailure', it', shouldBe', shouldSatisfy')
import Test.Hspec (Spec)

-- import App.Fossa.Config.Container.Analyze
import Control.Carrier.Diagnostics
import Data.Text (Text)
import Path.IO (getCurrentDir, withSystemTempDir)
import Test.Hspec.Core.Spec (runIO)

-- | Parses an arg string or raises an error
parseArgString :: (Has (Lift IO) sig m) => Parser a -> String -> m a
parseArgString parser = sendIO . handleParseResult . execParserPure (prefs mempty) (info parser progInfo) . words
  where
    progInfo =
      header "Test Arg Parser"

configFile :: Path Abs File -> ConfigFile
configFile path =
  ConfigFile
    { configVersion = 42
    , configServer = Nothing
    , configApiKey = Nothing
    , configReleaseGroup = Nothing
    , configProject = Nothing
    , configRevision = Nothing
    , configTargets = Nothing
    , configPaths = Nothing
    , configExperimental = Nothing
    , configVendoredDependencies = Nothing
    , configTelemetry = Nothing
    , configCustomLicenseSearch = Nothing
    , configKeywordSearch = Nothing
    , configOrgWideCustomLicenseConfigPolicy = Use
    , configConfigFilePath = path
    , configMavenScope = Nothing
    , configUv = Nothing
    , configReachability = Nothing
    }

fixtureDir :: Path Rel Dir
fixtureDir = $(mkRelDir "test/App/Fossa/Config/testdata")

-- | Tests that the config loader uses the directory set in the arguments
itShouldLoadFromTheConfiguredBaseDir ::
  Parser opts -> (opts -> EffectStack (Maybe ConfigFile)) -> Spec
itShouldLoadFromTheConfiguredBaseDir parser loadConfig = do
  currDir <- runIO getCurrentDir
  let scanDir = currDir </> fixtureDir
  it' "should load from the configured base dir" $ do
    let absFilePath = scanDir </> $(mkRelFile ".fossa.yml")
    options <- sendIO $ parseArgString parser (toFilePath scanDir)
    maybeConfigFile <- loadConfig options
    maybeConfigFile `shouldBe'` Just (configFile absFilePath)

itShouldFailWhenLabelsExceedFive :: Parser AnalyzeCliOpts -> Spec
itShouldFailWhenLabelsExceedFive parser =
  it' "should fail when labels exceed 5" $ do
    let p = execParserPure (prefs mempty) (info parser $ header "Test Arg Parser") []
    case getParseResult p of
      Nothing -> fatal ("test failed" :: Text)
      Just cliOpts -> do
        expectFatal' $ mergeOpts Nothing Nothing (EnvVars Nothing False False Nothing Nothing mempty) cliOpts

-- | Runs an action with the system temporary directory pointed at a new, empty
-- directory, so that nothing an earlier `fossa analyze` (or test) left in the
-- real one, such as the revision cache, is visible to it.
withEmptySystemTempDir :: IO a -> IO a
withEmptySystemTempDir act = withSystemTempDir "fossa-empty-tmp" $ \dir ->
  bracket (traverse (pointAt dir) tempDirVars) (traverse_ restore) (const act)
  where
    -- 'getTemporaryDirectory' reads TMPDIR on POSIX and TMP or TEMP on Windows.
    tempDirVars :: [String]
    tempDirVars = ["TMPDIR", "TMP", "TEMP"]

    pointAt :: Path Abs Dir -> String -> IO (String, Maybe String)
    pointAt dir var = do
      previous <- lookupEnv var
      setEnv var (toFilePath dir)
      pure (var, previous)

    restore :: (String, Maybe String) -> IO ()
    restore (var, previous) = maybe (unsetEnv var) (setEnv var) previous

-- | A revision collected from the expected source, with no warning left behind
-- by the fallback sources that were not needed.
shouldBeRevisionWithoutWarnings :: Has (Lift IO) sig m => Result ProjectRevision -> Text -> m ()
shouldBeRevisionWithoutWarnings result expected = case result of
  Failure _ _ -> expectationFailure' $ "expected a revision, got: " <> show result
  Success warnings revision -> do
    projectRevision revision `shouldBe'` expected
    warnings `shouldSatisfy'` null
