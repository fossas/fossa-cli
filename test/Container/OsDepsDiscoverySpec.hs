{-# LANGUAGE TemplateHaskell #-}

-- | Container OS-dependency discovery through the shared broadcast walk:
-- @layerAnalyzers (Just osInfo) True@ prepared and fanned out over an
-- 'IndexFileTree' rootfs, mirroring how "App.Fossa.Container.Sources.DockerArchive"
-- discovers OS package databases in a container layer.
module Container.OsDepsDiscoverySpec (
  spec,
) where

import App.Fossa.Analyze.DiscoveryDriver (PreparedEntry (..), entryConsumers, prepare, runDiscovery)
import App.Fossa.Config.Analyze (StrategyConfig (StrategyConfig), UseGitBackedCargoLocators (..))
import App.Fossa.Container.Sources.Discovery (layerAnalyzers)
import App.Types (Mode (NonStrict))
import Codec.Archive.Tar.Index (TarEntryOffset)
import Container.OsRelease (OsInfo (..))
import Container.TarballReadFs (runTarballReadFSIO)
import Control.Carrier.AtomicCounter (AtomicCounterC, runAtomicCounter)
import Control.Carrier.Debug (IgnoreDebugC, ignoreDebug)
import Control.Carrier.Diagnostics (DiagnosticsC)
import Control.Carrier.Reader (ReaderC, runReader)
import Control.Carrier.Stack (StackC, runStack)
import Control.Carrier.Telemetry (IgnoreTelemetryC, withoutTelemetry)
import Data.FileTree.IndexFileTree (SomeFileTree, empty, fixedVfsRoot, insert, toSomePath)
import Data.String.Conversion (toString)
import Data.Text (Text)
import Diag.Result (Result (Failure, Success), renderFailure)
import Discovery.Filters (AllFilters, MavenScopeFilters (MavenScopeIncludeFilters))
import Discovery.Walk.Broadcast (withWalkBroadcast)
import Effect.Exec (ExecIOC, runExecIO)
import Effect.Logger (IgnoreLoggerC, ignoreLogger, renderIt)
import Effect.ReadFS (ReadFSIOC)
import Path (Abs, Dir, File, Path, mkRelDir)
import Path.Internal (Path (..))
import Test.Effect (expectationFailure', handleDiag, shouldMatchList')
import Test.Fixtures (excludePath)
import Test.Hspec (Spec, SpecWith, describe, it)
import Type.Operator (type ($))
import Types (DiscoveredProject (projectPath, projectType), DiscoveredProjectType (..))

spec :: Spec
spec =
  describe "container OS-dependency discovery" $ do
    itEff "discovers each OS package database through the shared walk" mempty osDepsTree $ \found ->
      found `shouldMatchList'` expectedOsDeps

    itEff "excludes OS package databases under a path filter" (excludePath $(mkRelDir "var/lib/rpm")) osDepsTree $ \found ->
      found
        `shouldMatchList'` [ (AlpineDatabaseProjectType, Path "lib/apk/db/")
                           , (DpkgDatabaseProjectType, Path "var/lib/dpkg/")
                           , (DpkgDatabaseProjectType, Path "var/lib/dpkg/status.d/")
                           ]

itEff ::
  String ->
  AllFilters ->
  SomeFileTree TarEntryOffset ->
  ([(DiscoveredProjectType, Path Abs Dir)] -> EffStack ()) ->
  SpecWith ()
itEff msg filters tree assertions = it msg . runEff tree filters $ do
  found <- discoverOsDeps testOsInfo filters vfsRoot
  assertions found

testOsInfo :: OsInfo
testOsInfo = OsInfo "testos" "1.0"

discoverOsDeps ::
  OsInfo ->
  AllFilters ->
  Path Abs Dir ->
  EffStack [(DiscoveredProjectType, Path Abs Dir)]
discoverOsDeps osInfo filters basedir = do
  result <-
    runDiscovery $ do
      entries <- traverse prepare (layerAnalyzers (Just osInfo) True)
      withWalkBroadcast filters Nothing False basedir (concatMap entryConsumers entries)
      concat <$> traverse summarize entries
  case result of
    Failure ws errGroup -> do
      expectationFailure' . toString . renderIt $ renderFailure ws errGroup "discovery failed"
      pure []
    Success _ found -> pure found
  where
    summarize (PreparedEntry _ discover) = do
      projects <- discover basedir
      pure [(projectType p, projectPath p) | p <- projects]

osDepsTree :: SomeFileTree TarEntryOffset
osDepsTree =
  mkTree
    [ ("lib/apk/db/installed", Just 0)
    , ("var/lib/dpkg/status", Just 0)
    , ("var/lib/dpkg/status.d/cron", Just 0)
    , ("var/lib/dpkg/status.d/cron.md5sums", Just 0)
    , ("var/lib/rpm/Packages", Just 0)
    , ("var/lib/rpm/Packages.sqlite", Just 0)
    , ("var/lib/rpm/Packages.db", Just 0)
    ]

expectedOsDeps :: [(DiscoveredProjectType, Path Abs Dir)]
expectedOsDeps =
  [ (AlpineDatabaseProjectType, Path "lib/apk/db/")
  , (DpkgDatabaseProjectType, Path "var/lib/dpkg/")
  , -- 'cron.md5sums' is filtered out by the Dpkg visitor.
    (DpkgDatabaseProjectType, Path "var/lib/dpkg/status.d/")
  , (BerkeleyDBProjectType, Path "var/lib/rpm/")
  , (SqliteDBProjectType, Path "var/lib/rpm/")
  , (NDBProjectType, Path "var/lib/rpm/")
  ]

vfsRoot :: Path Abs Dir
vfsRoot = Path $ toString fixedVfsRoot

-- | Create a tree as though it had been read via @Tarball.mkFsFromChangeset@.
mkTree :: [(Text, Maybe TarEntryOffset)] -> SomeFileTree TarEntryOffset
mkTree = foldr (\(p, ref) tree -> insert (toSomePath p) ref tree) empty

-- | Run a container-style discovery action over a virtual rootfs.  The tar
-- path is never read: OS-dependency discovery only lists directories.
runEff :: SomeFileTree TarEntryOffset -> AllFilters -> EffStack () -> IO ()
runEff tree filters =
  runStack
    . ignoreLogger
    . handleDiag
    . ignoreDebug
    . runTarballReadFSIO tree unusedTarball
    . runExecIO
    . runAtomicCounter
    . withoutTelemetry
    . runReader NonStrict
    . runReader (MavenScopeIncludeFilters mempty)
    . runReader (StrategyConfig Nothing False (UseGitBackedCargoLocators False) False Nothing)
    . runReader filters
  where
    unusedTarball :: Path Abs File
    unusedTarball = Path "unused.tar"

type EffStack =
  ReaderC AllFilters
    $ ReaderC StrategyConfig
    $ ReaderC MavenScopeFilters
    $ ReaderC Mode
    $ IgnoreTelemetryC
    $ AtomicCounterC
    $ ExecIOC
    $ ReadFSIOC
    $ IgnoreDebugC
    $ DiagnosticsC
    $ IgnoreLoggerC
    $ StackC IO
