{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskell #-}

module Node.NodeSpec (spec) where

import Algebra.Graph.AdjacencyMap qualified as AM
import Control.Carrier.Reader (runReader)
import Data.Aeson (toJSON)
import Data.Foldable (for_)
import Data.Glob (unsafeGlobRel)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Set.NonEmpty (nonEmpty)
import Data.Tagged (applyTag)
import Data.Text (Text)
import DepTypes (DepEnvironment (EnvDevelopment, EnvProduction), Dependency (dependencyEnvironments, dependencyName, dependencyVersion), VerConstraint (CCompatible, CEq))
import Discovery.Filters (AllFilters (..), comboExclude, comboInclude, isDefaultNonProductionPath)
import Discovery.Walk (WalkStep (WalkSkipAll), walkWithFilters')
import Graphing qualified
import Path (Abs, Dir, Path, mkRelDir, mkRelFile, (</>))
import Path.IO (getCurrentDir)
import Strategy.Node (NodeProject (NPMLock), discover, discoverVisitor, extractDepListsForTargets, finalizeProjects, findWorkspaceBuildTargets, getDeps, pkgGraph, resolveNpmV3WorkspacePaths, resolvePnpmImporterKeys)
import Strategy.Node.PackageJson (
  FlatDeps (..),
  Manifest (..),
  NodePackage (NodePackage),
  PackageJson (
    PackageJson,
    packageDeps,
    packageDevDeps,
    packageLicense,
    packageLicenses,
    packageName,
    packagePeerDeps,
    packageVersion,
    packageWorkspaces
  ),
  PkgJsonGraph (PkgJsonGraph, jsonGraph, jsonLookup),
  PkgJsonLicense (LicenseText),
  PkgJsonWorkspaces (PkgJsonWorkspaces, unWorkspaces),
  Production,
 )
import Strategy.Node.Pnpm.Workspace (rebaseSetting)
import Test.Effect (expectationFailure', it', shouldBe', shouldSatisfy')
import Test.Hspec (Spec, describe, it, pendingWith, runIO, shouldBe)
import Types (
  BuildTarget (BuildTarget),
  DependencyResults (
    DependencyResults,
    dependencyGraph,
    dependencyGraphBreadth,
    dependencyManifestFiles
  ),
  DiscoveredProject (DiscoveredProject, projectBuildTargets, projectData, projectPath, projectType),
  DiscoveredProjectType (NpmProjectType, PnpmProjectType),
  FoundTargets (FoundTargets, ProjectWithoutTargets),
  GraphBreadth (Complete, Partial),
  TargetFilter (TypeTarget),
 )

spec :: Spec
spec = do
  currDir <- runIO getCurrentDir
  pkgJsonWorkspaceSpec currDir
  dotslashWorkspaceSpec currDir
  selfLoopWorkspaceSpec currDir
  npmLockAnalysisSpec currDir
  workspaceBuildTargetsSpec currDir
  extractDepListsForTargetsSpec currDir
  resolveNpmV3WorkspacePathsSpec currDir
  catalogFallbackSpec currDir
  pnpmWorkspaceIncludeSpec currDir
  rebaseSettingSpec currDir
  pnpmWorkspaceIncludeReviewSpec currDir
  pnpmIncludeReviewerSpec currDir
  pnpmIncludeGlobDisagreementSpec currDir
  resolvePnpmImporterKeysSpec currDir
  unnamedWorkspaceRootSpec currDir
  sharedWalkSpec currDir

-- | Pin the shared broadcast walk wiring ('discoverVisitor' collecting over
-- "Discovery.Walk.walkWithFilters'", 'finalizeProjects' batching) against the
-- pre-broadcast 'discover' path: both must find the same projects.
sharedWalkSpec :: Path Abs Dir -> Spec
sharedWalkSpec currDir = describe "shared broadcast walk (discoverVisitor + finalizeProjects)" $ do
  it' "discovers the same projects as discover" $
    do
      let workspaceDir = currDir </> $(mkRelDir "test/Node/testdata/workspace-test")
      oldProjects <- discover workspaceDir
      newProjects <- finalizeProjects workspaceDir (walkWithFilters' discoverVisitor workspaceDir)
      newProjects `shouldBe'` oldProjects

  it' "produces projects under a yarn-only allow-list (any-of family gate)" $
    do
      -- The strategy is keyed to npm for broadcast gating, but self-gates via
      -- withMultiToolFilter's any-of semantics over the JS tool family; a
      -- yarn-only include list must therefore still produce projects.
      let workspaceDir = currDir </> $(mkRelDir "test/Node/testdata/workspace-test")
          yarnOnly = (mempty :: AllFilters){includeFilters = comboInclude [TypeTarget "yarn"] []}
      oldProjects <- runReader yarnOnly (discover workspaceDir)
      newProjects <- runReader yarnOnly (finalizeProjects workspaceDir (walkWithFilters' discoverVisitor workspaceDir))
      newProjects `shouldBe'` oldProjects
      null newProjects `shouldBe'` False

  it' "produces nothing when no node-family tool is allow-listed" $
    do
      let workspaceDir = currDir </> $(mkRelDir "test/Node/testdata/workspace-test")
          cargoOnly = (mempty :: AllFilters){includeFilters = comboInclude [TypeTarget "cargo"] []}
      projects <- runReader cargoOnly (finalizeProjects workspaceDir (walkWithFilters' discoverVisitor workspaceDir))
      projects `shouldBe'` []

discoveredWorkSpaceProj :: Path Abs Dir -> DiscoveredProject NodeProject
discoveredWorkSpaceProj currDir =
  DiscoveredProject
    { projectType = NpmProjectType
    , projectPath = currDir </> $(mkRelDir "test/Node/testdata/workspace-test/")
    , projectBuildTargets =
        maybe ProjectWithoutTargets FoundTargets . nonEmpty $
          Set.fromList [BuildTarget "workspace-test", BuildTarget "pkg-a", BuildTarget "pkg-b"]
    , projectData =
        NPMLock
          ( Manifest
              { unManifest = currDir </> $(mkRelFile "test/Node/testdata/workspace-test/package-lock.json")
              }
          )
          ( PkgJsonGraph
              { jsonGraph =
                  AM.edges
                    [
                      ( Manifest{unManifest = workspaceManifest}
                      , Manifest{unManifest = packageBManifest}
                      )
                    ,
                      ( Manifest{unManifest = workspaceManifest}
                      , Manifest{unManifest = packageAManifest}
                      )
                    ]
              , jsonLookup =
                  Map.fromList
                    [
                      ( Manifest{unManifest = packageBManifest}
                      , PackageJson
                          { packageName = Just "pkg-b"
                          , packageVersion = Just "1.0.0"
                          , packageWorkspaces = PkgJsonWorkspaces{unWorkspaces = []}
                          , packageDeps = Map.empty
                          , packageDevDeps = Map.empty
                          , packageLicense = Just (LicenseText "ISC")
                          , packageLicenses = Nothing
                          , packagePeerDeps = Map.empty
                          }
                      )
                    ,
                      ( Manifest{unManifest = workspaceManifest}
                      , PackageJson
                          { packageName = Just "workspace-test"
                          , packageVersion = Just "1.0.0"
                          , packageWorkspaces =
                              PkgJsonWorkspaces
                                { unWorkspaces =
                                    [ unsafeGlobRel "pkg-a"
                                    , unsafeGlobRel "nested/pkg-b"
                                    ]
                                }
                          , packageDeps = Map.empty
                          , packageDevDeps = Map.empty
                          , packageLicense = Just (LicenseText "ISC")
                          , packageLicenses = Nothing
                          , packagePeerDeps = Map.empty
                          }
                      )
                    ,
                      ( Manifest{unManifest = packageAManifest}
                      , PackageJson
                          { packageName = Just "pkg-a"
                          , packageVersion = Just "1.0.0"
                          , packageWorkspaces = PkgJsonWorkspaces{unWorkspaces = []}
                          , packageDeps = Map.empty
                          , packageDevDeps = Map.empty
                          , packageLicense = Just (LicenseText "ISC")
                          , packageLicenses = Nothing
                          , packagePeerDeps = Map.empty
                          }
                      )
                    ]
              }
          )
    }
  where
    packageAManifest = currDir </> $(mkRelFile "test/Node/testdata/workspace-test/pkg-a/package.json")
    packageBManifest = currDir </> $(mkRelFile "test/Node/testdata/workspace-test/nested/pkg-b/package.json")
    workspaceManifest = currDir </> $(mkRelFile "test/Node/testdata/workspace-test/package.json")

discoveredWorkSpaceProjDeps :: Path Abs Dir -> DependencyResults
discoveredWorkSpaceProjDeps currDir =
  DependencyResults
    { dependencyGraph = Graphing.empty
    , dependencyGraphBreadth = Complete
    , dependencyManifestFiles = [currDir </> $(mkRelFile "test/Node/testdata/workspace-test/package-lock.json")]
    }

pkgJsonWorkspaceSpec :: Path Abs Dir -> Spec
pkgJsonWorkspaceSpec currDir = describe "NPM workspace detection" $ do
  let workspaceDir = currDir </> $(mkRelDir "test/Node/testdata/workspace-test")
  it' "Discovers workspace projects for workspaces " $ do
    discoveredProjects <- discover workspaceDir
    discoveredProjects `shouldBe'` [discoveredWorkSpaceProj currDir]

dotslashWorkspaceSpec :: Path Abs Dir -> Spec
dotslashWorkspaceSpec currDir = describe "Workspace globs with a leading ./" $ do
  let workspaceDir = currDir </> $(mkRelDir "test/Node/testdata/workspace-dotslash")
  it' "Links a ./-prefixed workspace member to its root" $ do
    discoveredProjects <- discover workspaceDir
    case discoveredProjects of
      [DiscoveredProject{..}] ->
        findWorkspaceBuildTargets (pkgGraph projectData)
          `shouldBe'` targetSet [BuildTarget "dotslash-root", BuildTarget "pkg-a"]
      _ ->
        expectationFailure' $
          "expected a single workspace project, got " <> show (length discoveredProjects)

  -- "shared" is a transitive of the member's production dep and of the root's
  -- dev tool. If the ./-linked member is severed it is only reachable through
  -- the dev tool, so it loses its production environment and the default filter
  -- drops it.
  it' "Keeps a ./-linked member's production transitive in the production environment" $ do
    discoveredProjects <- discover workspaceDir
    graphs <- traverse (\DiscoveredProject{..} -> dependencyGraph <$> getDeps projectBuildTargets projectData) discoveredProjects
    let sharedEnvs =
          foldMap (foldMap dependencyEnvironments . filter ((== "shared") . dependencyName) . Graphing.vertexList) graphs
    sharedEnvs `shouldSatisfy'` Set.member EnvProduction

selfLoopWorkspaceSpec :: Path Abs Dir -> Spec
selfLoopWorkspaceSpec currDir = describe "Whole-root workspace globs" $ do
  let workspaceDir = currDir </> $(mkRelDir "test/Node/testdata/workspace-selfloop")
  it' "Does not treat a '.' workspace glob as a cycle" $ do
    discoveredProjects <- discover workspaceDir
    case discoveredProjects of
      [DiscoveredProject{..}] ->
        findWorkspaceBuildTargets (pkgGraph projectData)
          `shouldBe'` targetSet [BuildTarget "selfloop-root", BuildTarget "pkg-a"]
      _ ->
        expectationFailure' $
          "expected a single workspace project, got " <> show (length discoveredProjects)

targetSet :: [BuildTarget] -> FoundTargets
targetSet = maybe ProjectWithoutTargets FoundTargets . nonEmpty . Set.fromList

npmLockAnalysisSpec :: Path Abs Dir -> Spec
npmLockAnalysisSpec currDir = do
  let workspaceDir = currDir </> $(mkRelDir "test/Node/testdata/workspace-test")

  describe "NPM Lock analysis" $ do
    it' "Ignores workspace packages in discovery/analysis of an NPMLock project" $ do
      discoveredProjects <- discover workspaceDir
      for_ discoveredProjects $
        \DiscoveredProject{..} ->
          do
            depGraph <- getDeps projectBuildTargets projectData
            depGraph `shouldBe'` discoveredWorkSpaceProjDeps currDir

workspaceBuildTargetsSpec :: Path Abs Dir -> Spec
workspaceBuildTargetsSpec currDir = describe "findWorkspaceBuildTargets" $ do
  it "returns FoundTargets with root and workspace member names" $ do
    let graph = workspaceGraphWithDeps currDir
        targets = findWorkspaceBuildTargets graph
        expected =
          maybe ProjectWithoutTargets FoundTargets . nonEmpty $
            Set.fromList [BuildTarget "workspace-test", BuildTarget "pkg-a", BuildTarget "pkg-b"]
    targets `shouldBe` expected

  it "returns ProjectWithoutTargets for single-package project" $ do
    let singleManifest = currDir </> $(mkRelFile "test/Node/testdata/workspace-test/package.json")
        graph =
          PkgJsonGraph
            { jsonGraph = AM.vertex (Manifest singleManifest)
            , jsonLookup =
                Map.fromList
                  [
                    ( Manifest singleManifest
                    , emptyPackageJson{packageName = Just "my-app"}
                    )
                  ]
            }
    findWorkspaceBuildTargets graph `shouldBe` ProjectWithoutTargets

extractDepListsForTargetsSpec :: Path Abs Dir -> Spec
extractDepListsForTargetsSpec currDir = describe "extractDepListsForTargets" $ do
  let graph = workspaceGraphWithDeps currDir

  it "includes all deps when ProjectWithoutTargets" $ do
    let result = extractDepListsForTargets ProjectWithoutTargets graph
    -- Should include deps from root, pkg-a, and pkg-b
    let expectedDirect =
          Set.fromList
            [ NodePackage "lodash" "^4.0.0"
            , NodePackage "express" "^4.0.0"
            , NodePackage "husky" "^8.0.0"
            ]
    directDeps result `shouldBe` applyTag @Production expectedDirect

  it "scopes deps to selected targets only" $ do
    let targets =
          maybe ProjectWithoutTargets FoundTargets . nonEmpty $
            Set.fromList [BuildTarget "pkg-a"]
        result = extractDepListsForTargets targets graph
    -- Should include only pkg-a's deps, not root or pkg-b
    let expectedDirect = Set.fromList [NodePackage "lodash" "^4.0.0"]
    directDeps result `shouldBe` applyTag @Production expectedDirect

  it "includes root deps when root target is selected" $ do
    let targets =
          maybe ProjectWithoutTargets FoundTargets . nonEmpty $
            Set.fromList [BuildTarget "workspace-test"]
        result = extractDepListsForTargets targets graph
    let expectedDirect = Set.fromList [NodePackage "husky" "^8.0.0"]
    directDeps result `shouldBe` applyTag @Production expectedDirect

  it "includes all deps when all targets selected" $ do
    let targets =
          maybe ProjectWithoutTargets FoundTargets . nonEmpty $
            Set.fromList [BuildTarget "workspace-test", BuildTarget "pkg-a", BuildTarget "pkg-b"]
        result = extractDepListsForTargets targets graph
    let expectedDirect =
          Set.fromList
            [ NodePackage "lodash" "^4.0.0"
            , NodePackage "express" "^4.0.0"
            , NodePackage "husky" "^8.0.0"
            ]
    directDeps result `shouldBe` applyTag @Production expectedDirect

resolveNpmV3WorkspacePathsSpec :: Path Abs Dir -> Spec
resolveNpmV3WorkspacePathsSpec currDir = describe "resolveNpmV3WorkspacePaths" $ do
  let graph = workspaceGraphWithDeps currDir
      forTargets names =
        resolveNpmV3WorkspacePaths
          (maybe ProjectWithoutTargets FoundTargets . nonEmpty $ Set.fromList (map BuildTarget names))
          graph

  it "returns Nothing when unscoped" $
    resolveNpmV3WorkspacePaths ProjectWithoutTargets graph `shouldBe` Nothing

  it "maps a workspace name to its root-relative lockfile path key" $
    -- pkg-a lives at ./pkg-a, where the folder basename equals the package name,
    -- so npm omits the lockfile "name"; resolving via package.json still finds it.
    forTargets ["pkg-a"] `shouldBe` Just (Set.fromList ["pkg-a"])

  it "maps the root target to the empty path key" $
    forTargets ["workspace-test"] `shouldBe` Just (Set.fromList [""])

  it "maps a nested workspace name to its nested path key" $
    forTargets ["pkg-b"] `shouldBe` Just (Set.fromList ["nested/pkg-b"])

  it "maps every selected target" $
    forTargets ["workspace-test", "pkg-a", "pkg-b"]
      `shouldBe` Just (Set.fromList ["", "pkg-a", "nested/pkg-b"])

  it "resolves no paths when no target matches a manifest" $
    forTargets ["does-not-exist"] `shouldBe` Just Set.empty

resolvePnpmImporterKeysSpec :: Path Abs Dir -> Spec
resolvePnpmImporterKeysSpec currDir = describe "resolvePnpmImporterKeys" $ do
  let graph = workspaceGraphWithDeps currDir
      forTargets names =
        resolvePnpmImporterKeys
          (maybe ProjectWithoutTargets FoundTargets . nonEmpty $ Set.fromList (map BuildTarget names))
          graph

  it "returns Nothing when unscoped" $
    resolvePnpmImporterKeys ProjectWithoutTargets graph `shouldBe` Nothing

  it "maps the root target to the \".\" importer key" $
    -- pnpm spells the workspace root "." where npm spells it "".
    forTargets ["workspace-test"] `shouldBe` Just (Set.fromList ["."])

  it "maps a workspace name to its root-relative importer key" $
    forTargets ["pkg-b"] `shouldBe` Just (Set.fromList ["nested/pkg-b"])

  it "maps every selected target" $
    forTargets ["workspace-test", "pkg-a", "pkg-b"]
      `shouldBe` Just (Set.fromList [".", "pkg-a", "nested/pkg-b"])

  it "resolves no importers when no target matches a manifest" $
    forTargets ["does-not-exist"] `shouldBe` Just Set.empty

-- | A workspace root with no @name@ cannot be selected by any target filter,
-- so no targets are offered at all and the whole workspace is analyzed as one.
-- That is what keeps the root's own dependencies from being dropped.
unnamedWorkspaceRootSpec :: Path Abs Dir -> Spec
unnamedWorkspaceRootSpec currDir = describe "workspace root without a name" $ do
  let graph = unnamedRootWorkspaceGraph currDir

  it "offers no build targets" $
    findWorkspaceBuildTargets graph `shouldBe` ProjectWithoutTargets

  it "still analyzes every manifest, root included" $
    directDeps (extractDepListsForTargets (findWorkspaceBuildTargets graph) graph)
      `shouldBe` applyTag @Production (Set.fromList [NodePackage "husky" "^8.0.0", NodePackage "lodash" "^4.0.0", NodePackage "express" "^4.0.0"])

  it "keeps every dependency when a member, rather than the root, is unnamed" $ do
    let namedGraph = workspaceGraphWithDeps currDir
        member = Manifest $ currDir </> $(mkRelFile "test/Node/testdata/workspace-test/pkg-a/package.json")
        graphWithUnnamedMember = namedGraph{jsonLookup = Map.adjust (\pj -> pj{packageName = Nothing}) member (jsonLookup namedGraph)}
        targets = findWorkspaceBuildTargets graphWithUnnamedMember
    targets `shouldBe` ProjectWithoutTargets
    resolvePnpmImporterKeys targets graphWithUnnamedMember `shouldBe` Nothing
    directDeps (extractDepListsForTargets targets graphWithUnnamedMember)
      `shouldBe` directDeps (extractDepListsForTargets ProjectWithoutTargets namedGraph)

-- | 'workspaceGraphWithDeps' with the root's @name@ field removed.
unnamedRootWorkspaceGraph :: Path Abs Dir -> PkgJsonGraph
unnamedRootWorkspaceGraph currDir =
  graph{jsonLookup = Map.adjust (\pj -> pj{packageName = Nothing}) (Manifest rootManifest) (jsonLookup graph)}
  where
    graph = workspaceGraphWithDeps currDir
    rootManifest = currDir </> $(mkRelFile "test/Node/testdata/workspace-test/package.json")

-- | A workspace graph with actual dependencies for testing extractDepListsForTargets.
workspaceGraphWithDeps :: Path Abs Dir -> PkgJsonGraph
workspaceGraphWithDeps currDir =
  PkgJsonGraph
    { jsonGraph =
        AM.edges
          [ (Manifest rootManifest, Manifest pkgAManifest)
          , (Manifest rootManifest, Manifest pkgBManifest)
          ]
    , jsonLookup =
        Map.fromList
          [
            ( Manifest rootManifest
            , emptyPackageJson
                { packageName = Just "workspace-test"
                , packageDeps = Map.fromList [("husky", "^8.0.0")]
                , packageWorkspaces =
                    PkgJsonWorkspaces
                      { unWorkspaces =
                          [ unsafeGlobRel "pkg-a"
                          , unsafeGlobRel "nested/pkg-b"
                          ]
                      }
                }
            )
          ,
            ( Manifest pkgAManifest
            , emptyPackageJson
                { packageName = Just "pkg-a"
                , packageDeps = Map.fromList [("lodash", "^4.0.0")]
                }
            )
          ,
            ( Manifest pkgBManifest
            , emptyPackageJson
                { packageName = Just "pkg-b"
                , packageDeps = Map.fromList [("express", "^4.0.0")]
                }
            )
          ]
    }
  where
    rootManifest = currDir </> $(mkRelFile "test/Node/testdata/workspace-test/package.json")
    pkgAManifest = currDir </> $(mkRelFile "test/Node/testdata/workspace-test/pkg-a/package.json")
    pkgBManifest = currDir </> $(mkRelFile "test/Node/testdata/workspace-test/nested/pkg-b/package.json")

emptyPackageJson :: PackageJson
emptyPackageJson =
  PackageJson
    { packageName = Nothing
    , packageVersion = Nothing
    , packageWorkspaces = PkgJsonWorkspaces{unWorkspaces = []}
    , packageDeps = Map.empty
    , packageDevDeps = Map.empty
    , packageLicense = Nothing
    , packageLicenses = Nothing
    , packagePeerDeps = Map.empty
    }

-- Exercise discovery and the actual package.json fallback without a lockfile.
catalogFallbackSpec :: Path Abs Dir -> Spec
catalogFallbackSpec currDir = describe "pnpm catalog fallback" $ do
  let root = currDir </> $(mkRelDir "test/Node/testdata/pnpm-catalog-fallback")
      browser = root </> $(mkRelDir "packages/browser")
      expectedBrowser =
        Set.fromList
          [ ("left-pad", Just (CCompatible "^1.3.0"), Set.singleton EnvProduction)
          , ("react", Just (CCompatible "^18.3.1"), Set.singleton EnvProduction)
          , ("is-odd", Just (CCompatible "^3.0.1"), Set.singleton EnvProduction)
          , ("typescript", Just (CCompatible "~5.4.0"), Set.singleton EnvDevelopment)
          ]
      summarize = Set.fromList . map (\dep -> (dependencyName dep, dependencyVersion dep, dependencyEnvironments dep)) . Graphing.vertexList . dependencyGraph
      analyzeDir dir = do
        projects <- discover dir
        length projects `shouldBe'` 1
        traverse (\DiscoveredProject{..} -> getDeps projectBuildTargets projectData) projects

  it' "resolves default and named catalogs from a member scan, preserving environments and ranges" $ do
    results <- analyzeDir browser
    for_ results $ \result -> do
      summarize result `shouldBe'` expectedBrowser
      dependencyGraphBreadth result `shouldBe'` Partial
      Set.fromList (dependencyManifestFiles result)
        `shouldBe'` Set.fromList
          [ browser </> $(mkRelFile "package.json")
          , root </> $(mkRelFile "pnpm-workspace.yaml")
          ]

  it' "resolves root and member references when the scan starts at the workspace root" $ do
    results <- analyzeDir root
    for_ results $ \result ->
      summarize result `shouldBe'` Set.insert ("colorjs", Just (CCompatible "0.1.9"), Set.singleton EnvProduction) expectedBrowser

  it' "keeps ordinary dependencies when no workspace file is available" $ do
    results <- analyzeDir $ currDir </> $(mkRelDir "test/Node/testdata/catalog-without-workspace")
    for_ results $ \result ->
      summarize result `shouldBe'` Set.singleton ("is-odd", Just (CCompatible "^3.0.1"), Set.singleton EnvProduction)

  for_ ["isolated", "broken", "missing"] $ \member -> do
    let dir = case member of
          "isolated" -> root </> $(mkRelDir "packages/isolated")
          "broken" -> root </> $(mkRelDir "packages/broken")
          _ -> root </> $(mkRelDir "packages/missing")
    it' ("preserves ordinary dependencies without borrowing an unrelated catalog: " <> member) $ do
      results <- analyzeDir dir
      for_ results $ \result ->
        summarize result `shouldBe'` Set.singleton ("is-odd", Just (CCompatible "^3.0.1"), Set.singleton EnvProduction)

-- The fixture's lockfile is from @pnpm install --lockfile-only@ with pnpm
-- 12.15.0. Its @pnpm-workspace.yaml@ moves @packages@ and the catalogs into
-- included files.
pnpmWorkspaceIncludeSpec :: Path Abs Dir -> Spec
pnpmWorkspaceIncludeSpec currDir = describe "pnpm-workspace.yaml include index" $ do
  let root = currDir </> $(mkRelDir "test/Node/testdata/pnpm-workspace-include")
      summarize = Set.fromList . map (\dep -> (dependencyName dep, dependencyVersion dep)) . Graphing.vertexList . dependencyGraph

  it' "reads packages from an included file, so members are not separate projects" $ do
    projects <- discover root
    map projectType projects `shouldBe'` [PnpmProjectType]
    results <- traverse (\DiscoveredProject{..} -> getDeps projectBuildTargets projectData) projects
    -- `pnpm list --recursive --depth Infinity --json --prod` with pnpm 12.15.0.
    map summarize results
      `shouldBe'` [ Set.fromList
                      [ ("is-odd", Just (CEq "3.0.1"))
                      , ("is-number", Just (CEq "6.0.0"))
                      , ("is-even", Just (CEq "1.0.0"))
                      , ("is-odd", Just (CEq "0.1.2"))
                      , ("is-number", Just (CEq "3.0.0"))
                      , ("kind-of", Just (CEq "3.2.2"))
                      , ("is-buffer", Just (CEq "1.1.6"))
                      ]
                  ]

  it' "reads catalogs from an included file when a member is scanned on its own" $ do
    projects <- discover $ root </> $(mkRelDir "packages/b")
    results <- traverse (\DiscoveredProject{..} -> getDeps projectBuildTargets projectData) projects
    -- The lockfile's `catalogs.legacy.is-even.specifier`.
    map summarize results `shouldBe'` [Set.singleton ("is-even", Just (CCompatible "1.0.0"))]

-- Expected values are from pnpm's own test
-- @relative_paths_are_measured_from_the_including_fragment@ in
-- @pnpm/crates/workspace/src/include/tests.rs@ at v12.15.0.
rebaseSettingSpec :: Path Abs Dir -> Spec
rebaseSettingSpec currDir = describe "rebaseSetting" $ do
  let workspace = currDir </> $(mkRelDir "ws")
      config = workspace </> $(mkRelDir "config")
      strings = toJSON @[Text]

  it "re-expresses packages globs, negated ones included, from the workspace root" $
    rebaseSetting config workspace "packages" (strings ["../packages/*", "!../packages/skip"])
      `shouldBe` strings ["packages/*", "!packages/skip"]

  it "measures globs in a fragment outside the workspace from that fragment" $
    rebaseSetting (currDir </> $(mkRelDir "shared")) workspace "packages" (strings ["pkgs/*"])
      `shouldBe` strings ["../shared/pkgs/*"]

  -- pnpm's @rebase::moves_with_its_file@.
  it "leaves globs that do not move with their file in place" $ do
    let fixed = strings ["/abs/*", "\\abs\\*", "~/pkgs/*", "$ROOT/pkgs/*", "C:/pkgs/*", ""]
    rebaseSetting config workspace "packages" fixed `shouldBe` fixed

-- Each fixture's lockfile is from @pnpm install --lockfile-only@ with pnpm
-- 12.15.0, and each expected set is the packages
-- `pnpm list --recursive --depth Infinity --json --prod` lists with pnpm
-- 12.15.0, after `pnpm install --frozen-lockfile`.
pnpmWorkspaceIncludeReviewSpec :: Path Abs Dir -> Spec
pnpmWorkspaceIncludeReviewSpec currDir = describe "pnpm-workspace.yaml include index (review)" $ do
  let testdata = currDir </> $(mkRelDir "test/Node/testdata")
      summarize = Set.fromList . map (\dep -> (dependencyName dep, dependencyVersion dep)) . Graphing.vertexList . dependencyGraph
      pnpmPackages = Set.fromList . map (\(name, version) -> (name, Just (CEq version)))
      analyzePnpmUnits projects = do
        results <- traverse (\DiscoveredProject{..} -> getDeps projectBuildTargets projectData) (filter ((== PnpmProjectType) . projectType) projects)
        pure (Set.unions (map summarize results))
      -- `fossa analyze` prunes the default non-production directories, such
      -- as `examples/`, while it walks.
      prunedVisitor root dir subdirs files =
        if dir /= root && isDefaultNonProductionPath root dir
          then pure ([], WalkSkipAll)
          else discoverVisitor dir subdirs files

  -- config/workspace.yaml: packages: ['../packages/*', '../examples/*'].
  -- pnpm's members are packages/a and examples/demo, but `fossa analyze`
  -- skips `examples/` by default (`--without-default-filters` turns that
  -- off), so the pnpm unit is scoped to the root and packages/a, and demo's
  -- dependencies are left out. That is what fossa 37ed56a (before `include`
  -- was read) reports for the same workspace written in pnpm-workspace.yaml
  -- itself, `packages: ['packages/*', 'examples/*']`, whose pnpm 12.15.0
  -- lockfile is identical: is-odd 3.0.1 and is-number 6.0.0.
  it' "leaves out a member under a default-filtered directory, as without include" $ do
    let root = testdata </> $(mkRelDir "pnpm-workspace-include-examples")
    projects <- finalizeProjects root (walkWithFilters' (prunedVisitor root) root)
    packages <- analyzePnpmUnits projects
    packages `shouldBe'` pnpmPackages [("is-odd", "3.0.1"), ("is-number", "6.0.0")]
    map projectType projects `shouldBe'` [PnpmProjectType]

  -- config/workspace.yaml: packages: ['../packages/{a,b}', '../libs/*'].
  it' "keeps the dependencies of members matched by a brace glob" $ do
    let root = testdata </> $(mkRelDir "pnpm-workspace-include-braces")
    projects <- discover root
    packages <- analyzePnpmUnits projects
    packages
      `shouldBe'` pnpmPackages
        [ ("is-number", "7.0.0")
        , ("is-odd", "3.0.1")
        , ("is-number", "6.0.0")
        , ("is-even", "1.0.0")
        , ("is-odd", "0.1.2")
        , ("is-number", "3.0.0")
        , ("kind-of", "3.2.2")
        , ("is-buffer", "1.1.6")
        ]

  it "reports members matched by a brace glob as part of the pnpm project" $
    pendingWith braceGlobsUnsupported

  -- pnpm-workspace.yaml: include: {./link/../workspace.yaml: [packages]},
  -- where link -> deep/inner. pnpm reads the file the OS resolves,
  -- deep/workspace.yaml (packages: ['packages/*']).
  it' "reads an included file the way the OS resolves its path" $ do
    let root = testdata </> $(mkRelDir "pnpm-workspace-include-symlink")
    projects <- discover root
    map projectType projects `shouldBe'` [PnpmProjectType]
    packages <- analyzePnpmUnits projects
    packages `shouldBe'` pnpmPackages [("is-odd", "3.0.1"), ("is-number", "6.0.0")]

-- Each fixture's lockfile is from @pnpm install --lockfile-only@ with pnpm
-- 12.15.0.
pnpmIncludeReviewerSpec :: Path Abs Dir -> Spec
pnpmIncludeReviewerSpec currDir = describe "pnpm 12.15 include (reviewer)" $ do
  let testdata = currDir </> $(mkRelDir "test/Node/testdata")
      names = Set.fromList . map dependencyName . Graphing.vertexList . dependencyGraph

  -- config/workspace.yaml: packages: ['../packages/{a,b}']. pnpm 12.15.0 has
  -- one workspace (root, a, b); `pnpm list --recursive --depth Infinity
  -- --json --prod` lists is-odd 3.0.1, is-number 6.0.0, is-even 1.0.0,
  -- is-odd 0.1.2, is-number 3.0.0, kind-of 3.2.2 and is-buffer 1.1.6, all
  -- from that workspace.
  it' "keeps the dependencies of members an included brace glob matches" $ do
    projects <- discover (testdata </> $(mkRelDir "pnpm-include-braces-review"))
    results <- traverse (\DiscoveredProject{..} -> getDeps projectBuildTargets projectData) (filter ((== PnpmProjectType) . projectType) projects)
    map names results `shouldBe'` [Set.fromList ["is-odd", "is-number", "is-even", "kind-of", "is-buffer"]]

  it "reports a workspace whose included packages use a brace glob as one pnpm project" $
    pendingWith braceGlobsUnsupported

  -- pnpm-workspace.yaml: packages: ['packages/*'], analyzed with
  -- `--exclude-path packages/b` (or `paths.exclude` in .fossa.yml). The build
  -- before the fix reported only a's dependencies.
  it' "leaves out the dependencies of a member under an excluded path" $ do
    let root = testdata </> $(mkRelDir "pnpm-exclude-path-review")
        filters = (mempty :: AllFilters){excludeFilters = comboExclude [] [$(mkRelDir "packages/b")]}
    projects <- runReader filters (finalizeProjects root (walkWithFilters' discoverVisitor root))
    results <- traverse (\DiscoveredProject{..} -> getDeps projectBuildTargets projectData) projects
    map names results `shouldBe'` [Set.fromList ["is-odd", "is-number"]]

-- Each fixture's lockfile is from @pnpm install --lockfile-only@ with pnpm
-- 12.15.0. Each expected package set is what
-- `pnpm list --recursive --depth Infinity --json --prod` lists with pnpm
-- 12.15.0 after `pnpm install --frozen-lockfile --ignore-scripts`, and each
-- expected membership is the importers pnpm 12.15.0 writes to the lockfile.
pnpmIncludeGlobDisagreementSpec :: Path Abs Dir -> Spec
pnpmIncludeGlobDisagreementSpec currDir = describe "pnpm 12.15 workspace globs that disagree with pnpm" $ do
  let testdata = currDir </> $(mkRelDir "test/Node/testdata")
      pnpmUnitPackages projects = do
        results <- traverse (\DiscoveredProject{..} -> getDeps projectBuildTargets projectData) (filter ((== PnpmProjectType) . projectType) projects)
        pure . Set.unions $ map (Set.fromList . map (\dep -> (dependencyName dep, dependencyVersion dep)) . Graphing.vertexList . dependencyGraph) results
      pnpmPackages = Set.fromList . map (\(name, version) -> (name, Just (CEq version)))
      -- root + one member with is-odd 3.0.1 + one with is-even 1.0.0
      oddAndEven =
        pnpmPackages
          [ ("is-odd", "3.0.1")
          , ("is-number", "6.0.0")
          , ("is-even", "1.0.0")
          , ("is-odd", "0.1.2")
          , ("is-number", "3.0.0")
          , ("kind-of", "3.2.2")
          , ("is-buffer", "1.1.6")
          ]

  -- ws.yaml (included from pnpm-workspace.yaml, beside it, so nothing is
  -- rebased): packages: ['packages/{a\,b,c}']. wax reads the escaped comma
  -- as a literal, so pnpm's members are packages/a,b and packages/c. fossa's
  -- matcher has no braces and matches neither, so no target can stand for
  -- their importers, and the pnpm unit keeps them.
  it' "keeps the dependencies of a member matched through an escaped comma in an included file" $ do
    projects <- discover (testdata </> $(mkRelDir "pnpm-reviewer-escape2"))
    packages <- pnpmUnitPackages projects
    packages `shouldBe'` oddAndEven

  -- The same glob written in pnpm-workspace.yaml itself.
  it' "keeps the dependencies of a member matched through an escaped comma" $ do
    projects <- discover (testdata </> $(mkRelDir "pnpm-reviewer-escape3"))
    packages <- pnpmUnitPackages projects
    packages `shouldBe'` oddAndEven

  -- pnpm-workspace.yaml: packages: ['packages/{[ab],c}']. pnpm's members are
  -- packages/a, packages/b and packages/c. fossa's matcher matches none of
  -- them, so the pnpm unit keeps every importer.
  it' "keeps the dependencies of members matched by a character class in a brace glob" $ do
    projects <- discover (testdata </> $(mkRelDir "pnpm-reviewer-classpartial"))
    packages <- pnpmUnitPackages projects
    packages `shouldBe'` (oddAndEven <> pnpmPackages [("is-number", "7.0.0")])

  -- pnpm-workspace.yaml: packages: ['packages/{.hidden,b}']. pnpm 12.15.0
  -- skips dot directories under a wildcard segment, so packages/.hidden is
  -- not a member (the lockfile's importers are . and packages/b), and its
  -- is-odd 3.0.1 is only reported if it stays its own npm project.
  it' "keeps a directory pnpm does not make a member as its own project" $ do
    let root = testdata </> $(mkRelDir "pnpm-reviewer-hiddenroot")
    projects <- discover root
    map projectType (filter ((== root </> $(mkRelDir "packages/.hidden")) . projectPath) projects)
      `shouldBe'` [NpmProjectType]

  -- ws.yaml (beside pnpm-workspace.yaml): packages: ['libs/../packages/*'].
  -- pnpm normalizes the pattern to packages/*, so a and b are members.
  it "reads an included glob with a '..' segment" $
    pendingWith "fossa keeps a '..' in a workspace glob, which pnpm's normalize_directory_pattern collapses; this predates pnpm 12.15, for the same glob in pnpm-workspace.yaml"

  -- config/ws.yaml: packages: ['../packages/{[ab],c?}']. pnpm's members are
  -- packages/a, packages/b and packages/c1.
  it "reads character classes and '?' in an included brace glob" $
    pendingWith "fossa's workspace glob matching has no braces, character classes or '?'; this predates pnpm 12.15"

  -- config/ws.yaml: packages: ['../packages/{<a:1,2>,zz}']. A wax repetition:
  -- pnpm's members are packages/a and packages/aa.
  it "reads a wax repetition in an included brace glob" $
    pendingWith "fossa's workspace glob matching has no braces or wax repetitions; this predates pnpm 12.15"

  -- config/ws.yaml: packages: ['../packages/*', 2023]. pnpm reads the number
  -- as the pattern '2023' (not rebased, so from the root): its members are
  -- packages/a and 2023. fossa rejects the whole list.
  it "reads an included packages list with a number" $
    pendingWith "fossa rejects a packages list with a number, which pnpm reads as a pattern; this predates pnpm 12.15, for the same list in pnpm-workspace.yaml"

braceGlobsUnsupported :: String
braceGlobsUnsupported = "fossa's workspace glob matching has no braces, so each member is also its own npm project, as for the same glob in pnpm-workspace.yaml before pnpm 12.15"
