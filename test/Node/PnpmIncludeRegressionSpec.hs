{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskell #-}

module Node.PnpmIncludeRegressionSpec (spec) where

import Control.Carrier.Reader (runReader)
import Data.Set qualified as Set
import Data.Set.NonEmpty (nonEmpty)
import Data.Text (Text)
import DepTypes (DepEnvironment (EnvProduction), Dependency (dependencyEnvironments, dependencyName, dependencyVersion), VerConstraint (CEq))
import Discovery.Filters (AllFilters (..), comboExclude, isDefaultNonProductionPath)
import Discovery.Walk (WalkStep (WalkSkipAll), walkWithFilters')
import Graphing qualified
import Path (mkRelDir, (</>))
import Path.IO (getCurrentDir)
import Strategy.Node (discover, discoverVisitor, finalizeProjects, getDeps)
import Test.Effect (it', shouldBe', shouldSatisfy')
import Test.Hspec (Spec, describe, runIO)
import Types (
  BuildTarget (BuildTarget),
  DependencyResults (dependencyGraph),
  DiscoveredProject (DiscoveredProject, projectBuildTargets, projectData, projectType),
  DiscoveredProjectType (PnpmProjectType),
  FoundTargets (FoundTargets, ProjectWithoutTargets),
 )

-- Each fixture's lockfile is from `pnpm install --lockfile-only` with pnpm
-- 12.15.0, and each package list is what
-- `pnpm list --recursive --depth Infinity --json --prod` lists with pnpm
-- 12.15.0.
spec :: Spec
spec = do
  currDir <- runIO getCurrentDir
  let testdata = currDir </> $(mkRelDir "test/Node/testdata")
      packagesOf = Set.fromList . map (\dep -> (dependencyName dep, dependencyVersion dep)) . Graphing.vertexList . dependencyGraph
      withEnvs = Set.fromList . map (\dep -> (dependencyName dep, dependencyVersion dep, dependencyEnvironments dep)) . Graphing.vertexList . dependencyGraph
      pnpmOnly = filter ((== PnpmProjectType) . projectType)
      analyzeAll = traverse (\DiscoveredProject{..} -> getDeps projectBuildTargets projectData)
      exact :: Text -> Text -> (Text, Maybe VerConstraint)
      exact name version = (name, Just (CEq version))

  describe "pnpm target scoping with members fossa's globs cannot match (regression)" $ do
    -- pnpm-workspace.yaml: packages: ['packages/{a,x}', 'libs/*']. libs/l
    -- depends on is-number 7.0.0 and has `a: workspace:*` in
    -- devDependencies; packages/a depends on is-odd 3.0.1. With
    -- `--only-target pnpm@./:l`, fossa 37ed56a reports is-number 7.0.0 in
    -- production and a's is-odd 3.0.1 (and is-number 6.0.0) only as
    -- development dependencies, reached through l's dev link. The fix also
    -- keeps packages/a as a selected importer in production, so is-odd 3.0.1
    -- becomes a production dependency of a selection that only reaches it
    -- through devDependencies.
    it' "keeps a member reached only through a dev link out of production under --only-target" $ do
      projects <- discover (testdata </> $(mkRelDir "pnpm-review-onlytarget-devlink"))
      results <- traverse (\DiscoveredProject{..} -> getDeps (onlyTarget "l") projectData) (pnpmOnly projects)
      let production = Set.unions (map (Set.filter (\(_, _, envs) -> EnvProduction `Set.member` envs) . withEnvs) results)
      Set.map (\(name, version, _) -> (name, version)) production `shouldBe'` Set.singleton (exact "is-number" "7.0.0")

    -- pnpm-workspace.yaml: packages: ['packages/{a,b}', 'libs/*'], analyzed
    -- with `--exclude-path packages/a` (or `paths.exclude: [packages/a]` in
    -- .fossa.yml). fossa 37ed56a reports none of a's dependencies; the fix
    -- reports is-odd 3.0.1 and is-number 6.0.0 from the excluded directory.
    it' "leaves out the dependencies of a brace-matched member under an excluded path" $ do
      let root = testdata </> $(mkRelDir "pnpm-review-excludepath-braces")
          filters = (mempty :: AllFilters){excludeFilters = comboExclude [] [$(mkRelDir "packages/a")]}
      projects <- runReader filters (finalizeProjects root (walkWithFilters' discoverVisitor root))
      results <- analyzeAll projects
      Set.unions (map packagesOf results) `shouldSatisfy'` (not . Set.member (exact "is-odd" "3.0.1"))

    -- pnpm-workspace.yaml: packages: ['packages/*', 'examples/{demo,other}'].
    -- `fossa analyze` skips `examples/` by default, and fossa 37ed56a
    -- leaves demo's is-even 1.0.0 out, as it does for 'examples/*' (see
    -- the fix's own pnpm-workspace-include-examples test). The fix reports
    -- it.
    it' "leaves out a brace-matched member under a default-filtered directory" $ do
      let root = testdata </> $(mkRelDir "pnpm-review-examples-braces")
          prunedVisitor dir subdirs files =
            if dir /= root && isDefaultNonProductionPath root dir
              then pure ([], WalkSkipAll)
              else discoverVisitor dir subdirs files
      projects <- finalizeProjects root (walkWithFilters' prunedVisitor root)
      results <- analyzeAll projects
      Set.unions (map packagesOf results) `shouldBe'` Set.fromList [exact "is-odd" "3.0.1", exact "is-number" "6.0.0"]

  describe "pnpm 12.15 include (regression and disagreements)" $ do
    -- pnpm-workspace.yaml: sharedWorkspaceLockfile: false, include:
    -- {./config/ws.yaml: [packages]}; config/ws.yaml: packages:
    -- ['../packages/*']. pnpm writes a lockfile in each member, and lists
    -- is-odd 3.0.1 (with is-number 6.0.0) for a and is-even 1.0.0 (with
    -- is-odd 0.1.2, is-number 3.0.0, kind-of 3.2.2, is-buffer 1.1.6) for b.
    -- fossa 37ed56a reported them from each member's own pnpm unit; the fix
    -- makes the members part of the root unit, whose lockfile only has the
    -- root importer, and reports nothing.
    it' "reports the members of a workspace without a shared lockfile" $ do
      projects <- discover (testdata </> $(mkRelDir "pnpm-review-include-noshared"))
      results <- analyzeAll projects
      Set.unions (map packagesOf results)
        `shouldBe'` Set.fromList
          [ exact "is-odd" "3.0.1"
          , exact "is-number" "6.0.0"
          , exact "is-even" "1.0.0"
          , exact "is-odd" "0.1.2"
          , exact "is-number" "3.0.0"
          , exact "kind-of" "3.2.2"
          , exact "is-buffer" "1.1.6"
          ]

    -- config/workspace.yaml: packages: ['../packages/{a,b}']. pnpm 12.15.0
    -- has one workspace (root, a, b); fossa also reports a and b as npm
    -- projects.
    it' "reports a workspace whose included packages use a brace glob as one pnpm project" $ do
      projects <- discover (testdata </> $(mkRelDir "pnpm-include-braces-review"))
      map projectType projects `shouldBe'` [PnpmProjectType]

    -- ws.yaml (beside pnpm-workspace.yaml): packages: ['libs/../packages/*'].
    -- pnpm's members are packages/a and packages/b.
    it' "reports a workspace whose included glob has a '..' segment as one pnpm project" $ do
      projects <- discover (testdata </> $(mkRelDir "pnpm-review-include-dotdot"))
      map projectType projects `shouldBe'` [PnpmProjectType]

    -- config/ws.yaml: packages: ['../packages/*', 2023]. pnpm's members are
    -- packages/a and 2023.
    it' "reports a workspace whose included packages list has a number as one pnpm project" $ do
      projects <- discover (testdata </> $(mkRelDir "pnpm-review-include-number"))
      map projectType projects `shouldBe'` [PnpmProjectType]
  where
    onlyTarget :: Text -> FoundTargets
    onlyTarget name = maybe ProjectWithoutTargets FoundTargets (nonEmpty (Set.singleton (BuildTarget name)))
