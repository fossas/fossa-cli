{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Cargo.AnalyzeSpec (
  spec,
) where

import App.Fossa.Analyze.Types (AnalyzeProject (analyzeProjectStaticOnly))
import App.Fossa.Config.Analyze (StrategyConfig (..), UseGitBackedCargoLocators (..))
import App.Types (Mode (..))
import Control.Carrier.Debug (IgnoreDebugC, ignoreDebug)
import Control.Carrier.Diagnostics (DiagnosticsC, runDiagnostics)
import Control.Carrier.Reader (ReaderC, runReader)
import Control.Carrier.Simple (SimpleC, interpret, sendSimple)
import Control.Carrier.Stack (StackC, runStack)
import Control.Carrier.Telemetry (IgnoreTelemetryC, withoutTelemetry)
import Control.Effect.Lift (sendIO)
import Control.Exception (finally)
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.Function ((&))
import Data.Set qualified as Set
import Data.String.Conversion (toString)
import Data.Text (Text)
import DepTypes
import Diag.Result (EmittedWarn, ErrGroup, Result (Failure, Success), renderFailure)
import Discovery.Filters (AllFilters, MavenScopeFilters (MavenScopeIncludeFilters))
import Effect.Exec (CmdFailure (..), CmdSuccess (..), Command, ExecF (..), ExecIOC, runExecIO)
import Effect.Logger (LoggerC, Severity (SevWarn), renderIt, withDefaultLogger)
import Effect.ReadFS (ReadFSErr (FileReadError), ReadFSF (..), ReadFSIOC, runReadFSIO)
import GraphUtil (expectDeps, expectDirect)
import Graphing qualified
import Path (Abs, Dir, Path, SomeBase, fromSomeDir, mkRelFile, parseAbsDir, toFilePath, (</>))
import Strategy.Cargo (
  CargoProject (..),
  analyze,
 )
import Strategy.Cargo.Lock qualified as Lock
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive)
import System.Exit (ExitCode (ExitFailure))
import System.Random (randomIO)
import Test.Effect (EffectStack, expectationFailure', itWithTempDir', shouldBe', shouldSatisfy')
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldContain, shouldSatisfy)
import Type.Operator (type ($))
import Types (
  DependencyResults (dependencyGraph, dependencyManifestFiles),
  FoundTargets (..),
  GraphBreadth (Complete),
 )

-- | A minimal carrier stack satisfying 'AnalyzeStaticTaskEffs'.
type StaticTestC m =
  ReaderC AllFilters
    $ ReaderC Mode
    $ ReaderC MavenScopeFilters
    $ ReaderC StrategyConfig
    $ ExecIOC
    $ ReadFSIOC
    $ IgnoreDebugC
    $ DiagnosticsC
    $ LoggerC
    $ StackC
    $ IgnoreTelemetryC
        m

-- | Stack used to run 'analyze' with a mocked 'Exec' (and real 'ReadFS') so
-- unit tests never invoke the real @cargo@ binary.
type AnalyzeTestC m =
  SimpleC ExecF
    $ ReadFSIOC
    $ IgnoreDebugC
    $ DiagnosticsC
    $ LoggerC
    $ StackC
    $ IgnoreTelemetryC
        m

-- | Interpret 'ReadFS' with the lockfile present but unreadable (pinning
-- 'readLockfile's 'Left (FileReadError ...)' branch) and every other
-- operation delegated to the real IO carrier. Mocking instead of chmod is
-- what keeps the spec portable: chmod-based unreadability is neither
-- Windows- nor root-independent.
mockReadFS :: forall x. ReadFSF x -> EffectStack x
mockReadFS = \case
  DoesFileExist _ -> pure True
  ReadContentsText' file -> pure (Left (FileReadError (toString file) "mocked unreadable Cargo.lock"))
  other -> sendSimple other

withMockReadFS :: SimpleC ReadFSF EffectStack a -> EffectStack a
withMockReadFS = interpret mockReadFS

demoManifest :: String
demoManifest =
  unlines
    [ "[package]"
    , "name = \"demo\""
    , "version = \"0.1.0\""
    , ""
    , "[dependencies]"
    , "serde = \"1\""
    ]

demoLock :: String
demoLock =
  unlines
    [ "version = 3"
    , ""
    , "[[package]]"
    , "name = \"demo\""
    , "version = \"0.1.0\""
    , "dependencies = [\"serde 1.0.100\"]"
    , ""
    , "[[package]]"
    , "name = \"serde\""
    , "version = \"1.0.100\""
    , "source = \"registry+https://github.com/rust-lang/crates.io-index\""
    , "checksum = \"abcd\""
    ]

corruptLock :: String
corruptLock = "version = "

demoDependency :: Dependency
demoDependency =
  Dependency
    { dependencyType = CargoType
    , dependencyName = "serde"
    , dependencyVersion = Just $ CEq "1.0.100"
    , dependencyLocations = []
    , dependencyEnvironments = Set.singleton EnvProduction
    , dependencyTags = mempty
    }

metadataDependency :: Dependency
metadataDependency = demoDependency{dependencyVersion = Just $ CEq "2.0.0"}

-- | Minimal valid @cargo metadata@ JSON: workspace member @demo@ depends on
-- @serde@ 2.0.0, distinct from the @demoLock@ fixture's 1.0.100.
metadataJson :: String
metadataJson =
  unlines
    [ "{"
    , "  \"packages\": [],"
    , "  \"workspace_members\": [\"path+file:///tmp/demo#demo@0.1.0\"],"
    , "  \"resolve\": {"
    , "    \"nodes\": ["
    , "      {"
    , "        \"id\": \"path+file:///tmp/demo#demo@0.1.0\","
    , "        \"deps\": ["
    , "          {"
    , "            \"pkg\": \"registry+https://github.com/rust-lang/crates.io-index#serde@2.0.0\","
    , "            \"dep_kinds\": [{\"kind\": null, \"target\": null}]"
    , "          }"
    , "        ]"
    , "      },"
    , "      {"
    , "        \"id\": \"registry+https://github.com/rust-lang/crates.io-index#serde@2.0.0\","
    , "        \"deps\": []"
    , "      }"
    , "    ]"
    , "  }"
    , "}"
    ]

metadataSucceeds :: Command -> SomeBase Dir -> Either CmdFailure CmdSuccess
metadataSucceeds _ _ = Right (CmdSuccess (BL8.pack metadataJson) "")

cargoFails :: Command -> SomeBase Dir -> Either CmdFailure CmdSuccess
cargoFails cmd dir =
  Left (CmdFailure cmd (fromSomeDir dir) (ExitFailure 1) "" "mocked cargo failure")

-- ===========================================================================
-- Pure source-selection decisions

sourceDecisionSpecs :: Spec
sourceDecisionSpecs =
  describe "lockfile source decisions" $ do
    let dummyLock = Lock.CargoLock 3 [] []
    describe "staticLockfileOutcome (static analysis)" $ do
      it "reports a missing lockfile" $
        Lock.staticLockfileOutcome Nothing `shouldBe` Lock.StaticMissingLockfile
      it "reports an unparseable lockfile" $
        Lock.staticLockfileOutcome (Just $ Left (Lock.TomlParseError "boom")) `shouldBe` Lock.StaticUnparseableLockfile (Lock.TomlParseError "boom")
      it "reports a parsable lockfile" $
        Lock.staticLockfileOutcome (Just $ Right dummyLock) `shouldBe` Lock.StaticUseLockfile dummyLock

-- ===========================================================================
-- Full (dynamic) analysis wiring

fullAnalysisSpecs :: Spec
fullAnalysisSpecs =
  describe "analyze (cargo metadata first, Cargo.lock fallback)" $ do
    it "uses cargo metadata when it succeeds" $
      withTempDirIO $ \dir -> do
        let tomlFile = dir </> $(mkRelFile "Cargo.toml")
            lockFile = dir </> $(mkRelFile "Cargo.lock")
        writeFile (toFilePath tomlFile) demoManifest
        -- The corrupt lockfile is never read: metadata succeeds first.
        writeFile (toFilePath lockFile) corruptLock
        res <- runAnalyze metadataSucceeds False (CargoProject dir tomlFile)
        case res of
          Failure ws eg ->
            expectationFailure $
              "expected metadata analysis to succeed, got: " <> toString (renderFailureText ws eg)
          Success _ (graph, breadth) -> do
            breadth `shouldBe` Complete
            expectDeps [metadataDependency] graph
            expectDirect [metadataDependency] graph
    it "falls back to Cargo.lock when cargo metadata fails" $
      withTempDirIO $ \dir -> do
        let tomlFile = dir </> $(mkRelFile "Cargo.toml")
            lockFile = dir </> $(mkRelFile "Cargo.lock")
        writeFile (toFilePath tomlFile) demoManifest
        writeFile (toFilePath lockFile) demoLock
        res <- runAnalyze cargoFails False (CargoProject dir tomlFile)
        case res of
          Failure ws eg ->
            expectationFailure $
              "expected lockfile fallback to succeed, got: " <> toString (renderFailureText ws eg)
          Success warnings (graph, breadth) -> do
            breadth `shouldBe` Complete
            expectDeps [demoDependency] graph
            expectDirect [demoDependency] graph
            length warnings `shouldSatisfy` (> 0)
    it "fails with both errors when metadata fails and no Cargo.lock exists" $
      withTempDirIO $ \dir -> do
        let tomlFile = dir </> $(mkRelFile "Cargo.toml")
        writeFile (toFilePath tomlFile) demoManifest
        res <- runAnalyze cargoFails False (CargoProject dir tomlFile)
        case res of
          Success _ _ -> expectationFailure "expected analysis to fail when metadata and lockfile are both unavailable"
          Failure ws eg ->
            let rendered = toString (renderFailureText ws eg)
             in do
                  rendered `shouldContain` "Could not generate lock file for cargo manifest"
                  rendered `shouldContain` "Cannot analyze Cargo project statically: no Cargo.lock was found"

-- ===========================================================================
-- Dynamic-mode lockfile reading (read-error tolerance)

lockfileReadSpecs :: Spec
lockfileReadSpecs =
  describe "readLockfile (static fallback)" $ do
    itWithTempDir' "returns Right Nothing when no Cargo.lock is present" $ \dir -> do
      res <- Lock.readLockfile dir
      res `shouldBe'` Right Nothing
    itWithTempDir' "returns the parsed lockfile when a parsable Cargo.lock is present" $ \dir -> do
      let lockFile = dir </> $(mkRelFile "Cargo.lock")
      sendIO $ writeFile (toFilePath lockFile) demoLock
      res <- Lock.readLockfile dir
      case res of
        Right (Just (Right lock)) -> do
          Lock.lockVersion lock `shouldBe'` 3
          map Lock.packageName (Lock.lockPackages lock) `shouldBe'` ["demo", "serde"]
        other -> expectationFailure' ("expected a parsed lockfile, got: " ++ show other)
    itWithTempDir' "surfaces Left with the read error when Cargo.lock cannot be read" $ \dir -> do
      let lockFile = dir </> $(mkRelFile "Cargo.lock")

      -- The dynamic fallback's warn + metadata failure reporting is not unit
      -- tested here: taking it would run cargo. This pins the read-error
      -- branch that feeds it.
      res <- withMockReadFS (Lock.readLockfile dir)
      case res of
        Left (FileReadError path reason) -> do
          path `shouldBe'` toFilePath lockFile
          reason `shouldSatisfy'` (/= "")
        other -> expectationFailure' ("expected a read error, got: " ++ show other)

-- ===========================================================================
-- Static analysis wiring

-- | Run 'analyze' with a mocked 'Exec' responder. The action never reaches
-- the real @cargo@ binary.
runAnalyze ::
  (Command -> SomeBase Dir -> Either CmdFailure CmdSuccess) ->
  Bool ->
  CargoProject ->
  IO (Result (Graphing.Graphing Dependency, GraphBreadth))
runAnalyze respond emitGitBackedLocators project =
  (analyze emitGitBackedLocators project :: AnalyzeTestC IO (Graphing.Graphing Dependency, GraphBreadth))
    & interpret (\(Exec dir cmd _) -> pure (respond cmd dir))
    & runReadFSIO
    & ignoreDebug
    & runDiagnostics
    & withDefaultLogger SevWarn
    & runStack
    & withoutTelemetry

-- | Run a static analysis with a minimal carrier stack. The lockfile
-- branches never use 'Exec'; the real 'Exec' carrier is present but idle.
runStaticAnalysis :: CargoProject -> IO (Result DependencyResults)
runStaticAnalysis project =
  ( analyzeProjectStaticOnly ProjectWithoutTargets project ::
      StaticTestC IO DependencyResults
  )
    & runReader (mempty :: AllFilters)
    & runReader (NonStrict :: Mode)
    & runReader (MavenScopeIncludeFilters mempty)
    & runReader (StrategyConfig Nothing False (UseGitBackedCargoLocators False) False Nothing)
    & runExecIO
    & runReadFSIO
    & ignoreDebug
    & runDiagnostics
    & withDefaultLogger SevWarn
    & runStack
    & withoutTelemetry

renderFailureText :: [EmittedWarn] -> ErrGroup -> Text
renderFailureText ws eg = renderIt (renderFailure ws eg "An issue occurred")

withTempDirIO :: (Path Abs Dir -> IO a) -> IO a
withTempDirIO act = do
  base <- getTemporaryDirectory
  junk :: Word <- randomIO
  let dirStr = base <> "/cargo-analyze-spec-" <> show junk
  dir <- case parseAbsDir dirStr of
    Just d -> pure d
    Nothing -> fail $ "unparseable temp dir: " <> dirStr
  createDirectoryIfMissing True (toFilePath dir)
  act dir `finally` removeDirectoryRecursive (toFilePath dir)

staticAnalysisSpecs :: Spec
staticAnalysisSpecs =
  describe "analyzeProjectStaticOnly (lockfile required)" $ do
    it "returns real results when a parsable Cargo.lock is present" $
      withTempDirIO $ \dir -> do
        let tomlFile = dir </> $(mkRelFile "Cargo.toml")
            lockFile = dir </> $(mkRelFile "Cargo.lock")
        writeFile (toFilePath tomlFile) demoManifest
        writeFile (toFilePath lockFile) demoLock
        let project = CargoProject dir tomlFile
        res <- runStaticAnalysis project
        case res of
          Failure ws eg -> expectationFailure $ "expected static analysis to succeed, got: " <> toString (renderFailureText ws eg)
          Success _ results -> do
            let graph = dependencyGraph results
            Graphing.vertexList graph `shouldContain` [demoDependency]
            dependencyManifestFiles results `shouldBe` [tomlFile]
    it "fatals with the missing-lockfile diagnostic when no Cargo.lock is present" $
      withTempDirIO $ \dir -> do
        let tomlFile = dir </> $(mkRelFile "Cargo.toml")
        writeFile (toFilePath tomlFile) demoManifest
        res <- runStaticAnalysis (CargoProject dir tomlFile)
        case res of
          Success _ _ -> expectationFailure "expected static analysis to fail without a Cargo.lock"
          Failure ws eg ->
            let rendered = renderFailureText ws eg
             in shouldContain (toString rendered) "Cannot analyze Cargo project statically: no Cargo.lock was found for cargo manifest"
    it "fatals with the unparseable-lockfile diagnostic when Cargo.lock cannot be parsed" $
      withTempDirIO $ \dir -> do
        let tomlFile = dir </> $(mkRelFile "Cargo.toml")
            lockFile = dir </> $(mkRelFile "Cargo.lock")
        writeFile (toFilePath tomlFile) demoManifest
        writeFile (toFilePath lockFile) corruptLock
        res <- runStaticAnalysis (CargoProject dir tomlFile)
        case res of
          Success _ _ -> expectationFailure "expected static analysis to fail for a corrupt Cargo.lock"
          Failure ws eg ->
            let rendered = renderFailureText ws eg
             in shouldContain (toString rendered) "Cannot analyze Cargo project statically: could not parse Cargo.lock for cargo manifest"

spec :: Spec
spec = do
  sourceDecisionSpecs
  fullAnalysisSpecs
  lockfileReadSpecs
  staticAnalysisSpecs
