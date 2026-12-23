{-# LANGUAGE TemplateHaskell #-}

module App.Fossa.Config.ConfigFileSpec (spec) where

import App.Fossa.Config.ConfigFile (ConfigFile (configReachability), resolveConfigFile)
import Control.Carrier.Diagnostics (DiagnosticsC, runDiagnostics)
import Control.Carrier.Stack (StackC, runStack)
import Control.Carrier.Writer.Strict (WriterC, runWriter)
import Data.Foldable (toList)
import Data.Maybe (isJust)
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

fixtureDir :: Path Rel Dir
fixtureDir = $(mkRelDir "test/App/Fossa/Config/testdata/reachability")

resolveFixture :: Path Abs Dir -> IO (Seq (Doc AnsiStyle), Result (Maybe ConfigFile))
resolveFixture cwd =
  runStack
    . runReadFSIO
    . runWriter
    . withWriterLogger @Seq SevWarn
    . runDiagnostics
    $ action
  where
    action :: DiagnosticsC (LoggerC (WriterC (Seq (Doc AnsiStyle)) (ReadFSIOC (StackC IO)))) (Maybe ConfigFile)
    action = resolveConfigFile (cwd </> fixtureDir) Nothing

spec :: Spec
spec = describe "resolveConfigFile" $
  it "accepts the removed reachability key and warns that it is ignored" $ do
    cwd <- PIO.getCurrentDir
    (logs, result) <- resolveFixture cwd
    case result of
      Success _ (Just cfg) -> isJust (configReachability cfg) `shouldBe` True
      _ -> expectationFailure "config file with reachability key failed to parse"
    map renderIt (toList logs) `shouldSatisfy` any (Text.isInfixOf "reachability")
