{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskell #-}

module Node.NodeSpec (spec) where

import Algebra.Graph.AdjacencyMap qualified as AM
import Control.Carrier.Reader (runReader)
import Data.Foldable (for_)
import Data.Glob (unsafeGlobRel)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Set.NonEmpty (nonEmpty)
import Data.Tagged (applyTag)
import DepTypes (DepEnvironment (EnvDevelopment, EnvProduction), Dependency (dependencyEnvironments, dependencyName, dependencyVersion), VerConstraint (CCompatible, CEq))
import Discovery.Filters (AllFilters (..), comboInclude)
import Discovery.Walk (walkWithFilters')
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
import Test.Effect (expectFatal', expectationFailure', it', shouldBe', shouldSatisfy')
import Test.Hspec (Spec, describe, it, runIO, shouldBe)
import Types (
  BuildTarget (BuildTarget),
  DependencyResults (
    DependencyResults,
    dependencyGraph,
    dependencyGraphBreadth,
    dependencyManifestFiles
  ),
  DiscoveredProject (DiscoveredProject, projectBuildTargets, projectData, projectPath, projectType),
  DiscoveredProjectType (NpmProjectType),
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
  npmLockfileVersionSpec currDir
  npmLockfileV4ReviewSpec currDir
  workspaceBuildTargetsSpec currDir
  extractDepListsForTargetsSpec currDir
  resolveNpmV3WorkspacePathsSpec currDir
  catalogFallbackSpec currDir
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

-- | The v4 fixture was written by npm 12.0.0 (@npm install --package-lock-only@)
-- for a project that patches is-number through @patchedDependencies@. The
-- expected packages come from @npm ls --package-lock-only --all@ on it,
-- marked with the two that @--omit=dev@ leaves out:
--
-- > patched-root@1.0.0
-- > +-- debug@4.3.4
-- > | `-- ms@2.1.2
-- > +-- is-number@7.0.0 [patched: patches/is-number@7.0.0.patch]
-- > `-- is-odd@3.0.1            (dev)
-- >   `-- is-number@6.0.0       (dev)
npmLockfileVersionSpec :: Path Abs Dir -> Spec
npmLockfileVersionSpec currDir = describe "NPM lockfileVersion" $ do
  let analyzeDir dir = do
        discoveredProjects <- discover dir
        traverse (\DiscoveredProject{..} -> dependencyGraph <$> getDeps projectBuildTargets projectData) discoveredProjects
      packagesOf =
        Set.fromList
          . map (\dep -> (dependencyName dep, dependencyVersion dep, dependencyEnvironments dep))
          . Graphing.vertexList

  it' "Reads a version 4 lockfile written for a patched dependency" $ do
    graphs <- analyzeDir $ currDir </> $(mkRelDir "test/Node/testdata/npm-lockfile-v4-patched")
    map packagesOf graphs
      `shouldBe'` [ Set.fromList
                      [ ("debug", Just (CEq "4.3.4"), Set.singleton EnvProduction)
                      , ("ms", Just (CEq "2.1.2"), Set.singleton EnvProduction)
                      , ("is-number", Just (CEq "7.0.0"), Set.singleton EnvProduction)
                      , ("is-odd", Just (CEq "3.0.1"), Set.singleton EnvDevelopment)
                      , ("is-number", Just (CEq "6.0.0"), Set.singleton EnvDevelopment)
                      ]
                  ]

  -- The v4 fixture with its lockfileVersion raised to 5. npm 12.0.0 refuses
  -- it with ELOCKFILEVERSION.
  it' "Fails on a lockfile newer than version 4" $
    expectFatal' . analyzeDir $
      currDir </> $(mkRelDir "test/Node/testdata/npm-lockfile-v5")

-- | Version 4 lockfiles written by npm 12.0.0 (@npm install --package-lock-only
-- --ignore-scripts@; @packageExtensions@ forces version 4). The expected
-- packages are what @npm ls --package-lock-only --all --json --omit=dev --long@
-- (npm 12.0.0) lists for the root project, by each entry's @name@ and
-- @version@, leaving out workspace members and @file:@ directories.
npmLockfileV4ReviewSpec :: Path Abs Dir -> Spec
npmLockfileV4ReviewSpec currDir = describe "NPM lockfileVersion 4 (review)" $ do
  let rootPackages dir = do
        discoveredProjects <- discover dir
        graphs <-
          traverse
            (\DiscoveredProject{..} -> (,) projectPath . dependencyGraph <$> getDeps projectBuildTargets projectData)
            discoveredProjects
        pure
          . Set.fromList
          . map (\dep -> (dependencyName dep, dependencyVersion dep))
          . concatMap
            ( filter ((== Set.singleton EnvProduction) . dependencyEnvironments)
                . Graphing.vertexList
                . snd
            )
          $ filter ((== dir) . fst) graphs

  -- npm ls: my-isnum@npm:is-number@7.0.0, listed as {"name": "is-number"}.
  it' "Reports an npm: alias under the aliased package's name" $ do
    let dir = currDir </> $(mkRelDir "test/Node/testdata/npm-lockfile-v4-alias")
    pkgs <- rootPackages dir
    pkgs
      `shouldBe'` Set.fromList
        [ ("debug", Just (CEq "4.3.4"))
        , ("isarray", Just (CEq "2.0.5"))
        , ("ms", Just (CEq "2.1.2"))
        , ("is-number", Just (CEq "7.0.0"))
        ]

  -- npm ls: inner@0.1.0 -> ./libs/inner, whose own dependency is ms@2.0.0.
  it' "Does not report a file: directory dependency" $ do
    let dir = currDir </> $(mkRelDir "test/Node/testdata/npm-lockfile-v4-file-dep")
    pkgs <- rootPackages dir
    pkgs
      `shouldBe'` Set.fromList
        [ ("debug", Just (CEq "4.3.4"))
        , ("isarray", Just (CEq "2.0.5"))
        , ("ms", Just (CEq "2.1.2"))
        , ("ms", Just (CEq "2.0.0"))
        ]

  -- npm ls: the root depends on its member ws-b@1.0.0 -> ./packages/b.
  it' "Does not report a workspace member the root depends on" $ do
    let dir = currDir </> $(mkRelDir "test/Node/testdata/npm-lockfile-v4-workspace-dep")
    pkgs <- rootPackages dir
    pkgs
      `shouldBe'` Set.fromList
        [ ("debug", Just (CEq "4.3.4"))
        , ("isarray", Just (CEq "2.0.5"))
        , ("ms", Just (CEq "2.1.2"))
        , ("is-odd", Just (CEq "3.0.1"))
        , ("is-number", Just (CEq "6.0.0"))
        , ("is-number", Just (CEq "7.0.0"))
        ]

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
