{-# LANGUAGE TemplateHaskell #-}

module App.Fossa.Config.ConfigFileSpec (spec) where

import App.Fossa.Config.ConfigFile (ConfigFile (configReachability), resolveConfigFile)
import Control.Carrier.Diagnostics (DiagnosticsC, runDiagnostics)
import Control.Carrier.Stack (StackC, runStack)
import Control.Carrier.Writer.Strict (WriterC, runWriter)
import Data.Foldable (toList)
import Data.Maybe (isJust, isNothing)
import Data.Sequence (Seq)
import Data.Text qualified as Text
import Diag.Result (Result (..))
import Effect.Logger (LoggerC, Severity (SevWarn), renderIt, withWriterLogger)
import Effect.ReadFS (ReadFSIOC, runReadFSIO)
import Path (Abs, Dir, Path, Rel, mkRelDir, (</>))
import Path.IO qualified as PIO
import Prettyprinter (Doc)
import Prettyprinter.Render.Terminal (AnsiStyle)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

reachabilityFixtureDir :: Path Rel Dir
reachabilityFixtureDir = $(mkRelDir "test/App/Fossa/Config/testdata/reachability")

withoutReachabilityFixtureDir :: Path Rel Dir
withoutReachabilityFixtureDir = $(mkRelDir "test/App/Fossa/Config/testdata/without-reachability")

type Logs = Seq (Doc AnsiStyle)

resolveFixture :: Path Abs Dir -> Maybe FilePath -> IO (Logs, Result (Maybe ConfigFile))
resolveFixture base path =
  runStack
    . runReadFSIO
    . runWriter
    . withWriterLogger @Seq SevWarn
    . runDiagnostics
    $ action
  where
    action :: DiagnosticsC (LoggerC (WriterC Logs (ReadFSIOC (StackC IO)))) (Maybe ConfigFile)
    action = resolveConfigFile base path

removalWarning :: Text.Text
removalWarning = "Reachability analysis has been removed"

spec :: Spec
spec = describe "resolveConfigFile" $ do
  describe "default config location" $ do
    it "accepts the removed reachability key and warns that it is ignored" $ do
      cwd <- PIO.getCurrentDir
      (logs, result) <- resolveFixture (cwd </> reachabilityFixtureDir) Nothing
      case result of
        Success _ (Just cfg) -> isJust (configReachability cfg) `shouldBe` True
        _ -> expectationFailure "config file with reachability key failed to parse"
      map renderIt (toList logs) `shouldSatisfy` any (Text.isInfixOf removalWarning)

    it "does not warn when the reachability key is absent" $ do
      cwd <- PIO.getCurrentDir
      (logs, result) <- resolveFixture (cwd </> withoutReachabilityFixtureDir) Nothing
      case result of
        Success _ (Just cfg) -> isNothing (configReachability cfg) `shouldBe` True
        _ -> expectationFailure "config file without reachability key failed to parse"
      map renderIt (toList logs) `shouldSatisfy` not . any (Text.isInfixOf removalWarning)

  describe "specified config file" $ do
    it "accepts the removed reachability key and warns that it is ignored" $ do
      cwd <- PIO.getCurrentDir
      (logs, result) <- resolveFixture (cwd </> reachabilityFixtureDir) (Just ".fossa.yml")
      case result of
        Success _ (Just cfg) -> isJust (configReachability cfg) `shouldBe` True
        _ -> expectationFailure "specified config file with reachability key failed to parse"
      map renderIt (toList logs) `shouldSatisfy` any (Text.isInfixOf removalWarning)

    it "does not warn when the reachability key is absent" $ do
      cwd <- PIO.getCurrentDir
      (logs, result) <- resolveFixture (cwd </> withoutReachabilityFixtureDir) (Just ".fossa.yml")
      case result of
        Success _ (Just cfg) -> isNothing (configReachability cfg) `shouldBe` True
        _ -> expectationFailure "specified config file without reachability key failed to parse"
      map renderIt (toList logs) `shouldSatisfy` not . any (Text.isInfixOf removalWarning)
