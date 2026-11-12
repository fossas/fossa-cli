{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE RecordWildCards #-}

module App.Fossa.Analyze (
  analyzeMain,
  updateProgress,
  runAnalyzers,
  runDependencyAnalysis,
  analyzeSubCommand,

  -- * Helpers
  toProjectResult,
  applyFiltersToProject,
  sendToDestination,

  -- * Fork alias translation (for testing)

  -- Re-exported from App.Fossa.Analyze.ForkAlias
  translateDependency,
  translateDependencyGraph,
  translateLocatorWithForkAliases,
  mkForkAliasMap,
) where

import App.Docs (userGuideUrl)
import App.Fossa.Analyze.Debug (DiagDebugC, collectDebugBundle, diagToDebug)
import App.Fossa.Analyze.Discover (
  DiscoverFunc (..),
  discoverFuncs,
 )
import App.Fossa.Analyze.Filter (
  CountedResult (..),
  checkForEmptyUpload,
 )
import App.Fossa.Analyze.ForkAlias (
  buildProject,
  collectForkAliasLabels,
  mergeForkAliasLabels,
  mkForkAliasMap,
  translateDependency,
  translateDependencyGraph,
  translateLocatorWithForkAliases,
 )
import App.Fossa.Analyze.Project (ProjectResult (..), mkResult)
import App.Fossa.Analyze.ProjectFindings (renderProjectFindings)
import App.Fossa.Analyze.ScanSummary (renderScanSummary)
import App.Fossa.Analyze.Types (
  AnalysisScanResult (AnalysisScanResult),
  AnalyzeProject (..),
  AnalyzeTaskEffs,
  DiscoveredProjectIdentifier (..),
  DiscoveredProjectScan (..),
 )
import App.Fossa.Analyze.Upload (ScanUnits (..), mergeSourceAndLicenseUnits, uploadSuccessfulAnalysis)
import App.Fossa.BinaryDeps (analyzeBinaryDeps)
import App.Fossa.Config.Analyze (
  AnalysisTacticTypes (..),
  AnalyzeCliOpts,
  AnalyzeConfig (..),
  BinaryDiscovery (BinaryDiscovery),
  DynamicLinkInspect (DynamicLinkInspect),
  IATAssertion (IATAssertion),
  IncludeAll (IncludeAll),
  NoDiscoveryExclusion (NoDiscoveryExclusion),
  ScanDestination (..),
  StrategyConfig (..),
  UnpackArchives (UnpackArchives),
  WithoutDefaultFilters (..),
 )
import App.Fossa.Config.Analyze qualified as Config
import App.Fossa.Config.Common (DestinationMeta (..), destinationApiOpts, destinationMetadata)
import App.Fossa.Ficus.Analyze (analyzeWithFicus)
import App.Fossa.Ficus.Types (FicusAnalysisResults (vendoredDependencyScanResults), FicusStrategy (FicusStrategySnippetScan, FicusStrategyVendetta), FicusVendoredDependencyScanResults (FicusVendoredDependencyScanResults))
import App.Fossa.Ficus.Workflow qualified as Workflow
import App.Fossa.FirstPartyScan (runFirstPartyScan)
import App.Fossa.Lernie.Analyze (analyzeWithLernie)
import App.Fossa.Lernie.Types (LernieResults (..))
import App.Fossa.ManualDeps (
  ForkAlias (..),
  ManualDepsResult (..),
  analyzeFossaDepsFile,
 )
import App.Fossa.PathDependency (enrichPathDependencies, enrichPathDependencies', withPathDependencyNudge)
import App.Fossa.PreflightChecks (PreflightCommandChecks (AnalyzeChecks), preflightChecks)
import App.Fossa.Reachability.Upload (analyzeForReachability, onlyFoundUnits)
import App.Fossa.Subcommand (SubCommand)
import App.Fossa.VSI.DynLinked (analyzeDynamicLinkedDeps)
import App.Fossa.VSI.IAT.AssertRevisionBinaries (assertRevisionBinaries)
import App.Fossa.VSI.Types qualified as VSI
import App.Fossa.VSIDeps (analyzeVSIDeps)
import App.Types (
  BaseDir (..),
  FirstPartyScansFlag (..),
  Mode (..),
  OverrideDynamicAnalysisBinary,
  ProjectRevision (..),
 )
import App.Util (FileAncestry, ancestryDirect, withPathPrefix)
import Control.Carrier.AtomicCounter (AtomicCounter, runAtomicCounter)
import Control.Carrier.Debug (Debug, debugMetadata, ignoreDebug)
import Control.Carrier.Diagnostics qualified as Diag
import Control.Carrier.Finally (Finally, Has, runFinally)
import Control.Carrier.FossaApiClient (runFossaApiClient)
import Control.Carrier.Output.IO (Output, output, runOutput)
import Control.Carrier.Reader (Reader, runReader)
import Control.Carrier.Stack.StickyLog (StickyLogStackC, stickyLogStack)
import Control.Carrier.StickyLogger (StickyLogger, logSticky', runStickyLogger)
import Control.Carrier.TaskPool (
  Progress (..),
  TaskPool,
  forkTask,
  withTaskPool,
 )
import Control.Concurrent (getNumCapabilities)
import Control.Effect.Diagnostics (fatalText, recover)
import Control.Effect.Exception (Lift)
import Control.Effect.FossaApiClient (FossaApiClient, getEndpointVersion)
import Control.Effect.Git (Git)
import Control.Effect.Lift (sendIO)
import Control.Effect.Stack (Stack, withEmptyStack)
import Control.Effect.Telemetry (Telemetry, trackDuration, trackResult, trackTimeSpent)
import Control.Monad (guard, join, unless, void, when)
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key (fromText)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as BL
import Data.Error (createBody)
import Data.Flag (Flag, fromFlag)
import Data.Foldable (for_, traverse_)
import Data.Functor (($>))
import Data.IORef (atomicModifyIORef', newIORef, readIORef, type IORef)
import Data.List.NonEmpty qualified as NE
import Data.Map qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, mapMaybe, maybeToList)
import Data.String.Conversion (decodeUtf8, toText)
import Data.Text (Text)
import Data.Text.Extra (showT)
import Data.Time.Clock (UTCTime, diffUTCTime, getCurrentTime)
import Data.Traversable (for)
import Diag.Diagnostic as DI
import Diag.Result (Result, resultToMaybe)
import Discovery.Archive qualified as Archive
import Discovery.Filters (AllFilters (..), MavenScopeFilters, applyFilters, combinedPathGlobs, combinedPaths, filterIsVSIOnly, globMatchesDir, ignoredPaths, isDefaultNonProductionPath, properAncestors)
import Discovery.Projects (withDiscoveredProjects)
import Discovery.Walk (enumeratePrunedSubtrees)
import Discovery.Walk.Broadcast (WalkConsumer (..), accumulateConsumer, withWalkBroadcast)
import Effect.Exec (Exec)
import Effect.Logger (
  Logger,
  Severity (..),
  logDebug,
  logInfo,
  logStdout,
  logWarn,
  renderIt,
 )
import Effect.ReadFS (ReadFS)
import Errata (Errata (..))
import Fossa.API.Types (Organization (Organization, orgSnippetScanSourceCodeRetentionDays, orgSupportsGitBackedCargoLocators, orgSupportsReachability))
import Path (Abs, Dir, Path, toFilePath)
import Path.IO (makeRelative)
import Prettyprinter (
  Pretty (pretty),
  annotate,
  viaShow,
  vsep,
 )
import Prettyprinter.Render.Terminal (
  Color (Cyan, Green, Yellow),
  color,
 )
import Srclib.Converter qualified as Srclib
import Srclib.Types (
  LicenseSourceUnit (..),
  Locator (..),
  SourceUnit (..),
  sourceUnitToFullSourceUnit,
  translateSourceUnitLocators,
 )
import System.FilePath ((</>))
import Types (DiscoveredProject (..), FoundTargets, projectTypeToText)

analyzeSubCommand :: SubCommand AnalyzeCliOpts AnalyzeConfig
analyzeSubCommand = Config.mkSubCommand dispatch

debugBundlePath :: FilePath
debugBundlePath = "fossa.debug.json"

dispatch ::
  ( Has Diag.Diagnostics sig m
  , Has Exec sig m
  , Has Git sig m
  , Has (Lift IO) sig m
  , Has Logger sig m
  , Has ReadFS sig m
  , Has Telemetry sig m
  ) =>
  AnalyzeConfig ->
  m ()
dispatch cfg = void $ analyzeMain cfg

-- This is just a handler for the Debug effect.
-- The real logic is in the inner analyze
analyzeMain ::
  ( Has Diag.Diagnostics sig m
  , Has Exec sig m
  , Has Git sig m
  , Has (Lift IO) sig m
  , Has Logger sig m
  , Has ReadFS sig m
  , Has Telemetry sig m
  ) =>
  AnalyzeConfig ->
  m Aeson.Value
analyzeMain cfg = case Config.debugDir cfg of
  Just debugDir -> do
    (bundle, res) <- collectDebugBundle cfg $ Diag.errorBoundaryIO $ analyze cfg
    sendIO $ do
      let debugJsonPath = debugDir </> debugBundlePath
      BL.writeFile debugJsonPath $ Aeson.encode bundle

    Diag.rethrow res
  Nothing -> ignoreDebug $ analyze cfg

runDependencyAnalysis ::
  ( AnalyzeProject proj
  , Aeson.ToJSON proj
  , Has (Lift IO) sig m
  , Has AtomicCounter sig m
  , Has Debug sig m
  , Has Logger sig m
  , Has ReadFS sig m
  , Has Exec sig m
  , Has (Output DiscoveredProjectScan) sig m
  , Has Stack sig m
  , Has (Reader StrategyConfig) sig m
  , Has (Reader MavenScopeFilters) sig m
  , Has (Reader Mode) sig m
  , Has (Reader AllFilters) sig m
  , Has (Reader OverrideDynamicAnalysisBinary) sig m
  , Has Telemetry sig m
  ) =>
  -- | Analysis base directory
  Path Abs Dir ->
  -- | Filters
  AllFilters ->
  Flag WithoutDefaultFilters ->
  -- | An optional path prefix to prepend to paths of discovered manifestFiles
  Maybe FileAncestry ->
  AnalysisTacticTypes ->
  -- | The project to analyze
  DiscoveredProject proj ->
  m ()
runDependencyAnalysis basedir filters withoutDefaultFilters pathPrefix allowedTactics project@DiscoveredProject{..} = do
  let dpi = DiscoveredProjectIdentifier projectPath projectType
  let hasNonProductionPath =
        not (fromFlag Config.WithoutDefaultFilters withoutDefaultFilters)
          && isDefaultNonProductionPath basedir projectPath

  case (applyFiltersToProject basedir pathPrefix filters project, hasNonProductionPath) of
    (Nothing, _) -> do
      logInfo $ "Skipping " <> pretty projectType <> " project at " <> viaShow projectPath <> ": no filters matched"
      output $ SkippedDueToProvidedFilter dpi
    (Just _, True) -> do
      logInfo $ "Skipping " <> pretty projectType <> " project at " <> viaShow projectPath <> " (default filtering)"
      output $ SkippedDueToDefaultFilter dpi
    (Just targets, False) -> do
      logInfo $ "Analyzing " <> pretty projectType <> " project at " <> pretty (toFilePath projectPath)
      let ctxMessage = "Project Analysis: " <> showT projectType
      graphResult <- Diag.runDiagnosticsIO . diagToDebug . stickyLogStack . withEmptyStack . Diag.context ctxMessage $ do
        debugMetadata "DiscoveredProject" project
        let analyzeFn = case allowedTactics of
              StaticOnly -> analyzeProjectStaticOnly
              Any -> analyzeProject
        trackTimeSpent (showT projectType) $ analyzeFn targets projectData
      Diag.flushLogs SevError SevDebug graphResult
      trackResult graphResult
      output $ Scanned dpi (mkResult basedir project pathPrefix <$> graphResult)

-- | Apply the user's path filters to a project's build targets.
-- @pathPrefix@ is the path of the archive the project was unpacked from, if any.
applyFiltersToProject :: Path Abs Dir -> Maybe FileAncestry -> AllFilters -> DiscoveredProject n -> Maybe FoundTargets
applyFiltersToProject basedir pathPrefix filters DiscoveredProject{..} =
  case makeRelative basedir projectPath of
    -- Projects are always discovered by walking @basedir@, so this should not
    -- happen. If that invariant is ever broken we have no path to filter on,
    -- so keep the project rather than silently dropping it.
    Nothing -> Just projectBuildTargets
    Just rel -> do
      let path = withPathPrefix pathPrefix rel
      if isJust pathPrefix && excludedByGlobAbove path
        then Nothing
        else applyFilters filters (toText projectType) path projectBuildTargets
  where
    -- Nothing prunes by an archive's own path or the folders above it, and
    -- 'applyFilters' only matches globs against the project's own path.
    excludedByGlobAbove path = any (\g -> any (globMatchesDir g) (properAncestors path)) (combinedPathGlobs (excludeFilters filters))

-- | Accumulates a discovery-only wall-clock span across every strategy's
-- discovery finalization: the earliest start (when 'runAnalyzers' begins) and
-- the latest successful finalization. Start is 'Nothing' until discovery
-- begins; end is 'Nothing' until a discovery succeeds. Written by
-- 'runAnalyzers', drained by 'analyze' after the task pool has drained.
type DiscoverySpanRef = IORef (Maybe UTCTime, Maybe UTCTime)

runAnalyzers ::
  ( AnalyzeTaskEffs sig m
  , Has (Output DiscoveredProjectScan) sig m
  , Has TaskPool sig m
  , Has AtomicCounter sig m
  ) =>
  AnalysisTacticTypes ->
  AllFilters ->
  Flag WithoutDefaultFilters ->
  Path Abs Dir ->
  Maybe FileAncestry ->
  DiscoverySpanRef ->
  m ()

-- | The monad strategy discovery runs in: the base effects wrapped in the
-- same carrier stack 'Discovery.Projects.withDiscoveredProjects' uses per
-- strategy fork.
type DiscoveryM m = StickyLogStackC (DiagDebugC (Diag.DiagnosticsC m))

-- | Run a 'DiscoveryM' computation to a 'Result' — one Diagnostics scope
-- around a whole discovery phase.  Carrier choice happens here and in the
-- top-level effect stack: this installs the interpreters
-- 'Discovery.Projects.withDiscoveredProjects' applies per strategy fork, so
-- discovery failures get the same context-stacked rendering everywhere.
runDiscovery ::
  ( Has (Lift IO) sig m
  , Has AtomicCounter sig m
  , Has Debug sig m
  , Has Logger sig m
  , Has Stack sig m
  ) =>
  DiscoveryM m a -> m (Result a)
runDiscovery = Diag.runDiagnosticsIO . diagToDebug . stickyLogStack . withEmptyStack

-- | A 'DiscoverFunc' prepared for the shared discovery walk: its broadcast
-- consumer(s) (empty for strategies that still discover themselves) and a
-- discovery action that reads the strategy's collected projects.
data PreparedEntry d where
  PreparedEntry ::
    ( AnalyzeProject p
    , Aeson.ToJSON p
    ) =>
    [WalkConsumer () d] ->
    (Path Abs Dir -> d [DiscoveredProject p]) ->
    PreparedEntry d

runAnalyzers allowedTactics filters withoutDefaultFilters basedir pathPrefix spanRef = do
  if filterIsVSIOnly filters
    then do
      logInfo "Running in VSI only mode, skipping other analyzers"
      pure ()
    else do
      -- Discovery starts here; analysis forks happen later, inside
      -- 'withDiscoveredProjects'. Multiple invocations (one per unpacked archive)
      -- fold into the same ref: keep the earliest start.
      sendIO $ do
        now <- getCurrentTime
        atomicModifyIORef' spanRef $ \(start, end) ->
          ((Just (maybe now (min now) start), end), ())
      entriesResult <-
        runDiscovery $ do
          entries <- traverse prepare discoverFuncs
          -- Prune the default non-production paths during the walk exactly when
          -- the project filter would discard them: 'withoutDefaultFilters' gates
          -- both, so the two cannot disagree.  (--debug-no-discovery-exclusion
          -- does not disable this -- the project filter ignores it too -- so
          -- results stay in parity.)
          withWalkBroadcast filters pathPrefix (not (fromFlag Config.WithoutDefaultFilters withoutDefaultFilters)) basedir (concatMap entryConsumers entries)
          pure entries
      Diag.withResult SevError SevWarn entriesResult (traverse_ single)
  where
    prepare ::
      (AnalyzeTaskEffs sig m) =>
      DiscoverFunc (DiscoveryM m) ->
      DiscoveryM m (PreparedEntry (DiscoveryM m))
    prepare dscover = case dscover of
      DiscoverFunc f -> pure (PreparedEntry [] f)
      WalkedFunc projectType visitor finalize -> do
        sink <- sendIO (newIORef (Right ([] :: [raw])))
        let msg = "Error discovering projects for " <> projectTypeToText projectType
            -- Read the sink in the strategy finalizer: a failure recorded during
            -- the walk makes this throw (see 'accumulateConsumer'), so
            -- 'withDiscoveredProjects' renders it at ERROR severity and discards
            -- the whole strategy — the pre-broadcast all-or-nothing contract.
            collect = do
              state <- sendIO (readIORef sink)
              case state of
                Left e -> fatalText e
                Right projects -> pure projects
        pure
          (PreparedEntry [accumulateConsumer projectType msg sink visitor] $ \dir -> finalize dir collect)

    entryConsumers (PreparedEntry cs _) = cs

    single (PreparedEntry _ discover) =
      withDiscoveredProjects
        ( \dir -> do
            projects <- discover dir
            recordDiscoveryEnd spanRef
            pure projects
        )
        basedir
        (runDependencyAnalysis basedir filters withoutDefaultFilters pathPrefix allowedTactics)

-- | Record a discovery completion time, keeping the latest. Only successful
-- discovery finalizations record an end: a strategy whose discovery fails (a
-- Diag failure or an exception, either caught by 'Diag.runDiagnosticsIO' in
-- "Discovery.Projects.withDiscoveredProjects") skips the record, so the span
-- ends at the last successful finalization.
recordDiscoveryEnd :: (Has (Lift IO) sig m) => DiscoverySpanRef -> m ()
recordDiscoveryEnd spanRef = sendIO $ do
  now <- getCurrentTime
  atomicModifyIORef' spanRef $ \(start, end) ->
    ((start, Just (maybe now (max now) end)), ())

-- | Walk the tree once at startup and surface every directory the path
-- filters will prune. Each prune is logged once at info level here, instead
-- of emitting per-strategy duplicates from inside the walker (~28 strategies
-- would otherwise each report the same prune). Short-circuits when no path
-- filters are configured so the extra walk is only paid for when it can
-- produce output.
logPrunedSubtrees ::
  ( Has Logger sig m
  , Has ReadFS sig m
  , Has Diag.Diagnostics sig m
  ) =>
  AllFilters ->
  Path Abs Dir ->
  m ()
logPrunedSubtrees filters basedir =
  unless (noPathFilters filters) $ do
    pruned <- enumeratePrunedSubtrees filters basedir
    for_ pruned $ \p ->
      logInfo $ "Skipping path " <> viaShow p <> " (excluded by paths filter)"
  where
    noPathFilters AllFilters{includeFilters = i, excludeFilters = e} =
      null (combinedPaths i)
        && null (combinedPathGlobs i)
        && null (combinedPaths e)
        && null (combinedPathGlobs e)

analyze ::
  ( Has Debug sig m
  , Has Diag.Diagnostics sig m
  , Has Exec sig m
  , Has Git sig m
  , Has (Lift IO) sig m
  , Has Logger sig m
  , Has ReadFS sig m
  , Has Telemetry sig m
  ) =>
  AnalyzeConfig ->
  m Aeson.Value
analyze cfg = Diag.context "fossa-analyze" $ do
  capabilities <- sendIO getNumCapabilities

  let maybeDestMeta = destinationMetadata destination
      maybeApiOpts = destinationApiOpts <$> maybeDestMeta
      BaseDir basedir = Config.baseDir cfg
      destination = Config.scanDestination cfg
      filters = Config.filterSet cfg
      iatAssertion = Config.iatAssertion $ Config.vsiOptions cfg
      includeAll = Config.includeAllDeps cfg
      jsonOutput = Config.jsonOutput cfg
      noDiscoveryExclusion = Config.noDiscoveryExclusion cfg
      revision = Config.projectRevision cfg
      skipResolutionSet = Config.vsiSkipSet $ Config.vsiOptions cfg
      vendoredDepsOptions = Config.vendoredDeps cfg
      grepOptions = Config.grepOptions cfg
      customFossaDepsFile = Config.customFossaDepsFile cfg
      shouldAnalyzePathDependencies = resolvePathDependencies $ Config.strategyConfig cfg
      allowedTactics = Config.allowedTacticTypes cfg
      withoutDefaultFilters = Config.withoutDefaultFilters cfg
      enableSnippetScan = Config.snippetScan cfg
      enableVendetta = Config.xVendetta cfg
      -- Discovery runs with `mempty` when `--no-discovery-exclusion` is set
      -- (see definition further down). Log against the same filter set so the
      -- startup output matches what discovery actually applies.
      discoveryFilters = if fromFlag NoDiscoveryExclusion noDiscoveryExclusion then mempty else filters

  logPrunedSubtrees discoveryFilters basedir

  manualDepsResult <-
    Diag.errorBoundaryIO . diagToDebug $
      if filterIsVSIOnly filters
        then do
          logInfo "Running in VSI only mode, skipping manual source units"
          pure $ ManualDepsResult Nothing []
        else timedPhase "fossa-deps" . runStickyLogger SevInfo $ analyzeFossaDepsFile basedir customFossaDepsFile maybeApiOpts vendoredDepsOptions
  let forkAliases = maybe [] manualDepsResultForkAliases (resultToMaybe manualDepsResult)
      manualSrcUnits = fmap manualDepsResultSourceUnit manualDepsResult

  orgInfo <-
    for
      maybeDestMeta
      ( \(DestinationMeta (apiOpts, metadata)) ->
          runFossaApiClient apiOpts . preflightChecks $ AnalyzeChecks revision metadata
      )

  -- additional source units are built outside the standard strategy flow, because they either
  -- require additional information (eg API credentials), or they return additional information (eg user deps).
  vsiResults <- Diag.errorBoundaryIO . diagToDebug $
    Diag.context "analyze-vsi" . runStickyLogger SevInfo . runFinally $ do
      let shouldRunVSI = fromFlag Config.VSIAnalysis $ Config.vsiAnalysisEnabled $ Config.vsiOptions cfg
      case (shouldRunVSI, maybeApiOpts) of
        (True, Just apiOpts') ->
          trackTimeSpent "phase/analyze-vsi" . runFossaApiClient apiOpts' $
            analyzeVSI basedir revision filters skipResolutionSet
        _ -> pure Nothing
  dynamicLinkedResults <-
    Diag.errorBoundaryIO
      . diagToDebug
      . runReader filters
      $ Diag.context "discover-dynamic-linking" . doAnalyzeDynamicLinkedBinary basedir . Config.dynamicLinkingTarget
      $ Config.vsiOptions cfg
  binarySearchResults <-
    Diag.errorBoundaryIO . diagToDebug $
      Diag.context "discover-binaries" $
        if (fromFlag BinaryDiscovery $ Config.binaryDiscoveryEnabled $ Config.vsiOptions cfg)
          then trackTimeSpent "phase/discover-binaries" $ analyzeDiscoverBinaries basedir filters
          else pure Nothing
  let ficusStrategies =
        catMaybes
          [ if enableSnippetScan then Just FicusStrategySnippetScan else Nothing
          , if enableVendetta then Just FicusStrategyVendetta else Nothing
          ]
  maybeFicusResults <-
    Diag.errorBoundaryIO . diagToDebug $
      if null ficusStrategies || filterIsVSIOnly filters
        then do
          pure Nothing
        else
          timedPhase "ficus-scanning"
            . runStickyLogger SevInfo
            $ analyzeWithFicus
              basedir
              maybeApiOpts
              revision
              ficusStrategies
              (Config.licenseScanPathFilters vendoredDepsOptions)
              (orgSnippetScanSourceCodeRetentionDays =<< orgInfo)
              (Config.debugDir cfg)
  let ficusResults = join $ resultToMaybe maybeFicusResults

  -- A failed run is loud but does not hold the dependency upload hostage. The
  -- result itself is uploaded from 'uploadSuccessfulAnalysis', because only the
  -- locator the server issues there identifies the revision to the consumer.
  workflowResult <-
    Diag.errorBoundaryIO . diagToDebug $
      traverse
        (\() -> timedPhase "x-workflow" $ Workflow.analyzeWithWorkflow basedir (Config.debugDir cfg))
        (guard (Config.xWorkflow cfg) :: Maybe ())
  let workflowData = join $ resultToMaybe workflowResult

  maybeLernieResults <-
    Diag.errorBoundaryIO . diagToDebug $
      if filterIsVSIOnly filters
        then do
          logInfo "Running in VSI only mode, skipping keyword search and custom-license search"
          pure Nothing
        else timedPhase "custom-license & keyword search" . runStickyLogger SevInfo $ analyzeWithLernie basedir maybeApiOpts grepOptions $ Config.licenseScanPathFilters vendoredDepsOptions
  let lernieResults = join . resultToMaybe $ maybeLernieResults

  let -- This makes nice with additionalSourceUnits below, but throws out additional Result data.
      -- This is ok because 'resultToMaybe' would do that anyway.
      -- We'll use the original results to output warnings/errors below.
      vsiResults' :: [SourceUnit]
      vsiResults' = fromMaybe [] $ join (resultToMaybe vsiResults)

      ficusResults' :: [SourceUnit]
      ficusResults' =
        maybeToList $
          ficusResults
            >>= vendoredDependencyScanResults
            >>= \(FicusVendoredDependencyScanResults maybeSrcUnit) -> maybeSrcUnit

      additionalSourceUnits :: [SourceUnit]
      additionalSourceUnits = vsiResults' <> ficusResults' <> mapMaybe (join . resultToMaybe) [manualSrcUnits, binarySearchResults, dynamicLinkedResults]
  traverse_ (Diag.flushLogs SevError SevDebug) [manualSrcUnits, binarySearchResults, dynamicLinkedResults]
  -- Flush logs using the original Result from VSI.
  traverse_ (Diag.flushLogs SevError SevDebug) [vsiResults]
  -- Flush logs from lernie
  traverse_ (Diag.flushLogs SevError SevDebug) [maybeLernieResults]
  -- Flush logs from ficus
  traverse_ (Diag.flushLogs SevError SevDebug) [maybeFicusResults]
  -- Flush logs from the x-workflow run
  traverse_ (Diag.flushLogs SevError SevDebug) [workflowResult]

  maybeFirstPartyScanResults <-
    Diag.errorBoundaryIO . diagToDebug $
      if firstPartyScansFlag cfg == FirstPartyScansOffFromFlag
        then do
          logInfo "first party scans forced off by the --experimental-block-first-party-scans flag. Skipping first party scans"
          pure Nothing
        else timedPhase "first-party-scans" . runStickyLogger SevInfo $ runFirstPartyScan basedir maybeApiOpts cfg
  let firstPartyScanResults = join . resultToMaybe $ maybeFirstPartyScanResults
  let strategyCfg =
        (Config.strategyConfig cfg)
          { Config.useGitBackedCargoLocators = Config.UseGitBackedCargoLocators $ maybe True orgSupportsGitBackedCargoLocators orgInfo
          }
  topLevelDiscoverySpan <- sendIO (newIORef (Nothing, Nothing) :: IO (IORef (Maybe UTCTime, Maybe UTCTime)))
  archiveDiscoverySpan <- sendIO (newIORef (Nothing, Nothing) :: IO (IORef (Maybe UTCTime, Maybe UTCTime)))
  (projectScans, ()) <-
    timedPhase "discovery/analysis tasks"
      . runOutput @DiscoveredProjectScan
      . runStickyLogger SevInfo
      . runFinally
      . withTaskPool capabilities updateProgress
      . runAtomicCounter
      . runReader strategyCfg
      . runReader (Config.mavenScopeFilterSet cfg)
      . runReader discoveryFilters
      . runReader (Config.overrideDynamicAnalysis cfg)
      . runReader (Config.mode cfg)
      $ do
        runAnalyzers allowedTactics filters withoutDefaultFilters basedir Nothing topLevelDiscoverySpan
        when (fromFlag UnpackArchives $ Config.unpackArchives cfg) $
          forkTask $ do
            res <-
              Diag.runDiagnosticsIO . diagToDebug . stickyLogStack . withEmptyStack $
                Archive.discover
                  ( \dir pathPrefix ->
                      runAnalyzers
                        allowedTactics
                        filters
                        withoutDefaultFilters
                        dir
                        pathPrefix
                        archiveDiscoverySpan
                  )
                  basedir
                  ancestryDirect
            Diag.withResult SevError SevWarn res (const (pure ()))

  emitDiscoverySpan "phase/discovery" topLevelDiscoverySpan
  emitDiscoverySpan "phase/discovery-unpacked-archives" archiveDiscoverySpan
  logDebug $ "Unfiltered project scans: " <> pretty (show projectScans)

  let filteredProjects = mapMaybe toProjectResult projectScans
  logDebug $ "Filtered project scans: " <> pretty (show filteredProjects)

  maybeEndpointAppVersion <- fmap join . for maybeApiOpts $
    \apiOpts -> runFossaApiClient apiOpts $ do
      -- Using 'recovery' as API corresponding to 'getEndpointVersion',
      -- seems to be not stable and we sometimes see TimeoutError in telemetry
      version <- recover getEndpointVersion
      debugMetadata "FossaEndpointCoreVersion" version
      pure version

  -- In our graph, we may have unresolved path dependencies
  -- If we are in output mode, do nothing. If we are in upload mode
  -- license scan all path dependencies, and upload findings to Endpoint,
  -- and queue a build for all path+ dependencies
  filteredProjects' <- case (shouldAnalyzePathDependencies, destinationMetadata destination) of
    (True, Just (DestinationMeta (apiOpts, _))) ->
      timedPhase "path-dependencies"
        . runFossaApiClient apiOpts
        $ runStickyLogger SevInfo
        $ traverse (enrichPathDependencies includeAll vendoredDepsOptions revision) filteredProjects
    (True, _) -> pure $ map enrichPathDependencies' filteredProjects
    (False, _) -> traverse (withPathDependencyNudge includeAll) filteredProjects
  logDebug $ "Filtered projects with path dependencies: " <> pretty (show filteredProjects')

  reachabilityUnitsResult <-
    case orgInfo of
      (Just (Organization{orgSupportsReachability = False})) -> pure []
      _ ->
        timedPhase "reachability analysis"
          . runReader (Config.reachabilityConfig cfg)
          . runReader filters
          $ analyzeForReachability projectScans
  let reachabilityUnits = onlyFoundUnits reachabilityUnitsResult

  let analysisResult = AnalysisScanResult projectScans vsiResults binarySearchResults maybeFicusResults manualSrcUnits dynamicLinkedResults maybeLernieResults reachabilityUnitsResult
      isDebugMode = isJust (Config.debugDir cfg)
  renderScanSummary isDebugMode maybeEndpointAppVersion analysisResult cfg

  -- Need to check if vendored is empty as well, even if its a boolean that vendoredDeps exist
  let licenseSourceUnits =
        case (firstPartyScanResults, lernieResultsSourceUnit =<< lernieResults) of
          (Nothing, Nothing) -> Nothing
          (Just firstParty, Just lernie) -> Just $ firstParty <> lernie
          (Nothing, Just lernie) -> Just lernie
          (Just firstParty, Nothing) -> Just firstParty
  let keywordSearchResultsFound = (maybe False (not . null . lernieResultsKeywordSearches) lernieResults)
  let forkAliasMap = mkForkAliasMap forkAliases

  -- The unfiltered (pre-prune) graphs rendered as a findings document, gated on
  -- --x-workflow like the workflow run. The renderer is total, so this cannot
  -- fail the analysis.
  let renderedFindings = if Config.xWorkflow cfg then Just (renderProjectFindings forkAliasMap filteredProjects') else Nothing

  -- The analysis-workflow upload caps payloads at ~30 MiB and a failed upload
  -- fails the run; findings are adjunct data, so an oversized document is
  -- dropped (with a warning) rather than dooming the upload.
  let dropOversizedFindings doc = do
        let oversized = BL.length (Aeson.encode doc) > 25 * 1024 * 1024
        when oversized $
          logWarn "projectFindings document exceeds the analysis-workflow ~30 MiB upload cap; dropping it instead of failing the run"
        pure (if oversized then Nothing else Just doc)
  projectFindings <- join <$> traverse dropOversizedFindings renderedFindings

  -- Collect labels from fork aliases to merge into source units
  let forkAliasLabels = collectForkAliasLabels forkAliases

  -- Convert projects to source units and translate fork aliases in them
  let scannedSourceUnits = map (Srclib.projectToSourceUnit (fromFlag IncludeAll includeAll)) filteredProjects'
  let translatedAdditionalSourceUnits = map (translateSourceUnitLocators (translateLocatorWithForkAliases forkAliasMap)) additionalSourceUnits
  let translatedScannedSourceUnits = map (translateSourceUnitLocators (translateLocatorWithForkAliases forkAliasMap)) scannedSourceUnits
  let allTranslatedSourceUnits = map (mergeForkAliasLabels forkAliasLabels) (translatedAdditionalSourceUnits ++ translatedScannedSourceUnits)

  let outputResult = buildResult allTranslatedSourceUnits filteredProjects' licenseSourceUnits forkAliasMap projectFindings

  scanUnits <-
    case (keywordSearchResultsFound, checkForEmptyUpload projectScans filteredProjects' allTranslatedSourceUnits licenseSourceUnits) of
      (False, NoneDiscovered) -> Diag.warn ErrNoProjectsDiscovered $> emptyScanUnits
      (True, NoneDiscovered) -> Diag.warn ErrOnlyKeywordSearchResultsFound $> emptyScanUnits
      (False, FilteredAll) -> Diag.warn ErrFilteredAllProjects $> emptyScanUnits
      (True, FilteredAll) -> Diag.warn ErrOnlyKeywordSearchResultsFound $> emptyScanUnits
      (_, CountedScanUnits scanUnits) -> pure scanUnits
  let doUpload (DestinationMeta (apiOpts, metadata)) =
        timedPhase "upload-results"
          . runFossaApiClient apiOpts
          $ do
            -- projectFindings is a CLI-owned key: the uploaded payload is the
            -- CLI's output, so our findings replace anything a workflow payload
            -- carries. Debug-level: nothing for a user to act on.
            when (clobbersProjectFindings projectFindings workflowData) $
              logDebug "ficus workflow payload already contains \"projectFindings\"; overwriting it with the analysis findings"
            locator <- uploadSuccessfulAnalysis (BaseDir basedir) metadata jsonOutput revision scanUnits reachabilityUnits ficusResults (unWorkflowUploadPayload <$> (fmap WorkflowUploadPayload workflowData <> fmap projectFindingsPayload projectFindings))
            doAssertRevisionBinaries iatAssertion locator
  sendToDestination doUpload destination outputResult

  pure outputResult
  where
    emptyScanUnits :: ScanUnits
    emptyScanUnits = SourceUnitOnly []

-- | Runs one phase of 'analyze' under a diagnostic context and records its wall-clock time in telemetry as
-- @phase/<name>@. The per-analyzer timings from 'runDependencyAnalysis' overlap, since analyzers run in parallel;
-- the phases run one after another, so their timings break down the command's duration.
timedPhase :: (Has Diag.Diagnostics sig m, Has Telemetry sig m) => Text -> m a -> m a
timedPhase name = trackTimeSpent ("phase/" <> name) . Diag.context name

-- | Emit the accumulated discovery-only span as a telemetry duration. Skips
-- the emit unless both a start and a successful end were recorded (e.g.
-- VSI-only mode, no archives were unpacked, or every discovery failed — a
-- start-only span would understate a discovery round that ran and failed).
emitDiscoverySpan :: (Has (Lift IO) sig m, Has Telemetry sig m) => Text -> DiscoverySpanRef -> m ()
emitDiscoverySpan name spanRef =
  sendIO (readIORef spanRef) >>= \case
    (Just start, Just end) -> trackDuration name (realToFrac (diffUTCTime end start))
    _ -> pure ()

-- | 'OutputStdout' has no API session and no server-issued locator, so nothing
-- reaches the server from that branch, the workflow result included.
sendToDestination ::
  ( Has (Lift IO) sig m
  , Has Logger sig m
  ) =>
  (DestinationMeta -> m ()) ->
  ScanDestination ->
  Aeson.Value ->
  m ()
sendToDestination upload destination result =
  case destination of
    OutputStdout -> logStdout . decodeUtf8 $ Aeson.encode result
    UploadScan meta -> upload meta
    OutputAndUpload meta -> do
      logStdout . decodeUtf8 $ Aeson.encode result
      upload meta

toProjectResult :: DiscoveredProjectScan -> Maybe ProjectResult
toProjectResult (SkippedDueToProvidedFilter _) = Nothing
toProjectResult (SkippedDueToDefaultFilter _) = Nothing
toProjectResult (Scanned _ res) = resultToMaybe res

analyzeVSI ::
  ( Has Diag.Diagnostics sig m
  , Has (Lift IO) sig m
  , Has Logger sig m
  , Has StickyLogger sig m
  , Has ReadFS sig m
  , Has Finally sig m
  , Has FossaApiClient sig m
  ) =>
  Path Abs Dir ->
  ProjectRevision ->
  AllFilters ->
  VSI.SkipResolution ->
  m (Maybe [SourceUnit])
analyzeVSI dir revision filters skipResolving = do
  logInfo "Running VSI analysis"

  let skippedLocators = VSI.unVSISkipResolution skipResolving
  unless (null skippedLocators) $
    do
      logInfo "Skipping resolution of the following locators:"
      traverse_ (logInfo . pretty . VSI.renderLocator) skippedLocators

  analyzeVSIDeps dir revision filters skipResolving

analyzeDiscoverBinaries ::
  ( Has Diag.Diagnostics sig m
  , Has (Lift IO) sig m
  , Has Logger sig m
  , Has ReadFS sig m
  ) =>
  Path Abs Dir ->
  AllFilters ->
  m (Maybe SourceUnit)
analyzeDiscoverBinaries dir filters = do
  if filterIsVSIOnly filters
    then do
      logInfo "Running in VSI only mode, skipping binary discovery"
      pure Nothing
    else do
      logInfo "Discovering binary files as dependencies"
      analyzeBinaryDeps dir filters

doAssertRevisionBinaries ::
  ( Has Diag.Diagnostics sig m
  , Has FossaApiClient sig m
  , Has ReadFS sig m
  , Has (Lift IO) sig m
  , Has Logger sig m
  ) =>
  IATAssertion ->
  Locator ->
  m ()
doAssertRevisionBinaries (IATAssertion (Just dir)) locator =
  assertRevisionBinaries dir locator
doAssertRevisionBinaries _ _ = pure ()

doAnalyzeDynamicLinkedBinary ::
  ( Has Diag.Diagnostics sig m
  , Has (Lift IO) sig m
  , Has Logger sig m
  , Has ReadFS sig m
  , Has Exec sig m
  , Has (Reader AllFilters) sig m
  , Has Telemetry sig m
  ) =>
  Path Abs Dir ->
  DynamicLinkInspect ->
  m (Maybe SourceUnit)
doAnalyzeDynamicLinkedBinary root (DynamicLinkInspect (Just target)) =
  trackTimeSpent "phase/discover-dynamic-linking" $ analyzeDynamicLinkedDeps root target
doAnalyzeDynamicLinkedBinary _ _ = pure Nothing

data AnalyzeError
  = ErrNoProjectsDiscovered
  | ErrFilteredAllProjects
  | ErrOnlyKeywordSearchResultsFound

instance Diag.ToDiagnostic AnalyzeError where
  renderDiagnostic :: AnalyzeError -> Errata
  renderDiagnostic ErrNoProjectsDiscovered = do
    let help = "Refer to the provided documentation to ensure your project is supported"
    let body = createBody Nothing (Just userGuideUrl) Nothing (Just help) Nothing
    Errata (Just "No analysis targets found in directory") [] (Just body)
  renderDiagnostic ErrFilteredAllProjects = do
    let content =
          renderIt $
            vsep
              [ "This may be occurring because: "
              , ""
              , " * No manual or vendor dependencies were provided with `fossa-deps` file."
              , " * Exclusion filters were used, filtering out discovered projects. "
              , " * Discovered projects resided in following ignored path by default:"
              , vsep $ map (\i -> pretty $ "    * " <> toText i) ignoredPaths
              , ""
              ]
        body = createBody (Just content) (Just userGuideUrl) Nothing Nothing Nothing
    Errata (Just "Filtered out all projects") [] (Just body)
  renderDiagnostic ErrOnlyKeywordSearchResultsFound = do
    let body =
          renderIt $
            vsep
              [ "Matches to your keyword searches were found, but no other analysis targets were found."
              , "This error can be safely ignored if you are only expecting keyword search results."
              ]
    Errata (Just "Only keyword search results found") [] (Just body)

-- | True when the CLI-owned @projectFindings@ key would replace an existing
-- @projectFindings@ key in the ficus payload. Overwriting is by contract (the
-- uploaded payload is the CLI's output), hence debug visibility only.
clobbersProjectFindings :: Maybe Aeson.Value -> Maybe Aeson.Value -> Bool
clobbersProjectFindings (Just _) (Just (Aeson.Object obj)) = KeyMap.member (fromText "projectFindings") obj
clobbersProjectFindings _ _ = False

-- | The JSON payload uploaded to the analysis-workflows endpoint. Combines by
-- object key-union with the RIGHT operand winning, so the CLI-owned
-- @projectFindings@ key (from 'projectFindingsPayload') replaces any key a
-- workflow payload carries. The workflow payload is always a JSON object per
-- the WorkflowResult contract; the non-object branch is defensive only.
newtype WorkflowUploadPayload = WorkflowUploadPayload {unWorkflowUploadPayload :: Aeson.Value}
  deriving stock (Eq, Show)

instance Semigroup WorkflowUploadPayload where
  WorkflowUploadPayload left <> WorkflowUploadPayload right = case (left, right) of
    (Aeson.Object ka, Aeson.Object kb) -> WorkflowUploadPayload (Aeson.Object (KeyMap.union kb ka))
    (_, right') -> WorkflowUploadPayload right'

instance Monoid WorkflowUploadPayload where
  mempty = WorkflowUploadPayload (Aeson.Object KeyMap.empty)

-- | The findings' contribution to the upload payload.
projectFindingsPayload :: Aeson.Value -> WorkflowUploadPayload
projectFindingsPayload doc = WorkflowUploadPayload (Aeson.object [fromText "projectFindings" .= doc])

buildResult :: [SourceUnit] -> [ProjectResult] -> Maybe LicenseSourceUnit -> Map.Map Locator ForkAlias -> Maybe Aeson.Value -> Aeson.Value
buildResult srcUnits projects licenseSourceUnits forkAliasMap projectFindings =
  Aeson.object $
    [ "projects" .= map (buildProject forkAliasMap) projects
    , "sourceUnits" .= mergedUnits
    ]
      <> case projectFindings of
        Nothing -> []
        Just findings -> [("projectFindings", findings)]
  where
    mergedUnits = case licenseSourceUnits of
      Nothing -> map sourceUnitToFullSourceUnit srcUnits
      Just licenseUnits -> do
        NE.toList $ mergeSourceAndLicenseUnits srcUnits licenseUnits

updateProgress :: Has StickyLogger sig m => Progress -> m ()
updateProgress Progress{..} =
  logSticky'
    ( "[ "
        <> annotate (color Cyan) (pretty pQueued)
        <> " Waiting / "
        <> annotate (color Yellow) (pretty pRunning)
        <> " Running / "
        <> annotate (color Green) (pretty pCompleted)
        <> " Completed"
        <> " ]"
    )
