{-# LANGUAGE TemplateHaskell #-}

module Node.PackageLockV3Spec (
  spec,
) where

import Data.Aeson (eitherDecodeFileStrict', eitherDecodeStrict)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.String.Conversion (toString)
import Data.Text (Text)
import Data.Text qualified as Text
import DepTypes (
  DepEnvironment (EnvDevelopment, EnvProduction),
  DepType (NodeJSType),
  Dependency (..),
  VerConstraint (CEq),
 )
import Effect.ReadFS (readContentsJson)
import GraphUtil (
  expectDep,
  expectDeps,
  expectDirect,
  expectEdge,
 )
import Graphing (Graphing)
import Graphing qualified
import Path (Abs, Dir, File, Path, Rel, mkRelDir, mkRelFile, (</>))
import Path.IO (getCurrentDir)
import Srclib.Converter (toSourceUnit)
import Srclib.Types (
  SourceUnit (sourceUnitBuild),
  SourceUnitBuild (buildDependencies),
 )
import Strategy.Node.Npm.PackageLockV3 (
  NpmLockV3Resolved (unNpmLockV3Resolved),
  PackageLockV3 (lockFileVersion, packages),
  PackageLockV3Package (plV3PkgResolved),
  PackageName (PackageName),
  PackagePath (PackageLockV3PathKey, PackageLockV3Root, PackageLockV3WorkSpace),
  buildGraph,
  isV3Compatible,
  parsePathKey,
  vendorPrefixes,
 )
import Test.Effect (it', shouldBe')
import Test.Hspec (Expectation, Spec, describe, expectationFailure, it, runIO, shouldBe)
import Types (DiscoveredProjectType (NpmProjectType), GraphBreadth (Complete))

fixtureSimplePackageLockPath :: Path Rel File
fixtureSimplePackageLockPath = $(mkRelFile "simple-package-lock.json")

multiLevelVendorLockPath :: Path Rel File
multiLevelVendorLockPath = $(mkRelFile "multi-level-vendor-package-lock.json")

workspaceNestedModulePackageLockPath :: Path Rel File
workspaceNestedModulePackageLockPath = $(mkRelFile "ws-nested-module-package-lock.json")

workspaceLinksPackageLockPath :: Path Rel File
workspaceLinksPackageLockPath = $(mkRelFile "workspace-links-package-lock.json")

namelessWorkspacePackageLockPath :: Path Rel File
namelessWorkspacePackageLockPath = $(mkRelFile "nameless-workspace-package-lock.json")

workspaceNameInModulePathLockPath :: Path Rel File
workspaceNameInModulePathLockPath = $(mkRelFile "ws-name-in-module-path-package-lock.json")

aliasedPackageLockPath :: Path Rel File
aliasedPackageLockPath = $(mkRelFile "aliased-package-lock.json")

aliasedWorkspacePackageLockPath :: Path Rel File
aliasedWorkspacePackageLockPath = $(mkRelFile "aliased-workspace-package-lock.json")

spec :: Spec
spec = do
  currentDir <- runIO getCurrentDir
  let parsingFixtureDir = currentDir </> $(mkRelDir "test/Node/testdata/lockfileV3/parsing/")
  let graphingFixtureDir = currentDir </> $(mkRelDir "test/Node/testdata/lockfileV3/graphing/")

  -- Resolved Field
  packageLockParseSpec parsingFixtureDir
  packageLockRejectSpec

  -- Helpers
  isV3CompatibleSpec
  parsePathKeySpec
  vendorPrefixesSpec

  -- Parse and Validate Graphing
  checkGraph (graphingFixtureDir </> fixtureSimplePackageLockPath) simplePackageLockGraphSpec
  checkGraph (graphingFixtureDir </> workspaceNestedModulePackageLockPath) workspaceNestedModulePackageLockGraphSpec
  checkGraph (graphingFixtureDir </> multiLevelVendorLockPath) multiLevelVendorLockGraphSpec
  checkGraph (graphingFixtureDir </> workspaceNameInModulePathLockPath) workspaceNameInModulePathGraphSpec
  checkGraph (graphingFixtureDir </> aliasedPackageLockPath) aliasedPackageLockGraphSpec
  checkGraph (graphingFixtureDir </> aliasedWorkspacePackageLockPath) aliasedWorkspacePackageLockGraphSpec

  -- Target scoping
  checkGraph (graphingFixtureDir </> fixtureSimplePackageLockPath) simplePackageLockScopingSpec
  checkGraph (graphingFixtureDir </> workspaceLinksPackageLockPath) workspaceLinksGraphSpec
  checkGraph (graphingFixtureDir </> namelessWorkspacePackageLockPath) namelessWorkspaceScopingSpec

vendorPrefixesSpec :: Spec
vendorPrefixesSpec = do
  describe "vendorPrefixes" $ do
    it "should return all possible prefix until root, when workspace is not provided" $ do
      vendorPrefixes "node_modules/a" Nothing
        `shouldBe` [ "node_modules/a/node_modules/"
                   , "node_modules/"
                   ]

      vendorPrefixes "node_modules/a/node_modules/b" Nothing
        `shouldBe` [ "node_modules/a/node_modules/b/node_modules/"
                   , "node_modules/a/node_modules/"
                   , "node_modules/"
                   ]

      vendorPrefixes "node_modules/@someOrg/a/node_modules/b" Nothing
        `shouldBe` [ "node_modules/@someOrg/a/node_modules/b/node_modules/"
                   , "node_modules/@someOrg/a/node_modules/"
                   , "node_modules/"
                   ]

    it "should return all possible prefix until root, when workspace is provided" $ do
      vendorPrefixes "ws/myPkg" (Just "ws/myPkg")
        `shouldBe` [ "ws/myPkg/node_modules/"
                   ]

      vendorPrefixes "ws/myPkg/node_modules/a" (Just "ws/myPkg")
        `shouldBe` [ "ws/myPkg/node_modules/a/node_modules/"
                   , "ws/myPkg/node_modules/"
                   ]

      vendorPrefixes "ws/myPkg/node_modules/a/node_modules/b" (Just "ws/myPkg")
        `shouldBe` [ "ws/myPkg/node_modules/a/node_modules/b/node_modules/"
                   , "ws/myPkg/node_modules/a/node_modules/"
                   , "ws/myPkg/node_modules/"
                   ]

      vendorPrefixes "ws/myPkg/node_modules/@someOrg/a/node_modules/b" (Just "ws/myPkg")
        `shouldBe` [ "ws/myPkg/node_modules/@someOrg/a/node_modules/b/node_modules/"
                   , "ws/myPkg/node_modules/@someOrg/a/node_modules/"
                   , "ws/myPkg/node_modules/"
                   ]

    it "should only strip the leading workspace path, even when it recurs in a module name" $ do
      vendorPrefixes "ui/node_modules/@radix-ui/react-slot" (Just "ui")
        `shouldBe` [ "ui/node_modules/@radix-ui/react-slot/node_modules/"
                   , "ui/node_modules/"
                   ]

isV3CompatibleSpec :: Spec
isV3CompatibleSpec = do
  describe "isV3Compatible" $ do
    it "should return false for version 1" $
      (isV3Compatible 1) `shouldBe` False

    it "should return false for version 2" $
      (isV3Compatible 2) `shouldBe` False

    it "should return true for version 3" $
      (isV3Compatible 3) `shouldBe` True

    it "should return false for version 4" $
      (isV3Compatible 4) `shouldBe` False

parsePathKeySpec :: Spec
parsePathKeySpec = do
  describe "parsePathKey" $ do
    describe "parse root" $
      it "should parse for root package path" $
        parsePathKey "" `shouldBe` PackageLockV3Root

    describe "parse package module" $ do
      it "should parse for top level path" $
        parsePathKey "node_modules/pkg"
          `shouldBe` PackageLockV3PathKey "node_modules/" (PackageName "pkg")

      it "should parse for vendor path" $
        parsePathKey "node_modules/pkg/node_modules/pkgDeep"
          `shouldBe` PackageLockV3PathKey "node_modules/pkg/node_modules/" (PackageName "pkgDeep")

      it "should parse for nested vendor path" $
        parsePathKey "node_modules/pkg/node_modules/pkgDeep/node_modules/pkgDeepLevel2"
          `shouldBe` PackageLockV3PathKey "node_modules/pkg/node_modules/pkgDeep/node_modules/" (PackageName "pkgDeepLevel2")

      it "should parse for vendor path in workspace" $
        parsePathKey "myWorkspace/node_modules/pkg"
          `shouldBe` PackageLockV3PathKey "myWorkspace/node_modules/" (PackageName "pkg")

      it "should parse for nested vendor path in workspace" $
        parsePathKey "myWorkspace/node_modules/pkg/node_modules/pkgDeep"
          `shouldBe` PackageLockV3PathKey "myWorkspace/node_modules/pkg/node_modules/" (PackageName "pkgDeep")

      it "should parse for org scoped packages" $
        parsePathKey "node_modules/@myOrg/pkg"
          `shouldBe` PackageLockV3PathKey "node_modules/" (PackageName "@myOrg/pkg")

    describe "parse workspace" $
      it "should parse for top level workspace" $
        parsePathKey "myWorkspace" `shouldBe` PackageLockV3WorkSpace "myWorkspace"

packageLockParseSpec :: Path Abs Dir -> Spec
packageLockParseSpec testDir =
  describe "parsing package-json.lock's resolved field" $ do
    it' "Should ignore \"resolved\": <bool> in package-lock.json" $ do
      let packageLock = testDir </> $(mkRelFile "boolean-resolved-package-lock.json")
      pkgLockV3 <- readContentsJson packageLock
      let foo =
            unNpmLockV3Resolved . plV3PkgResolved
              =<< Map.lookup
                (PackageLockV3PathKey "node_modules/" $ PackageName "foo")
                (packages pkgLockV3)
      foo `shouldBe'` Nothing

    it' "Should parse \"resolved\": <string> in package-lock.json" $ do
      let packageLock = testDir </> $(mkRelFile "string-resolved-package-lock.json")
      pkgLockV3 <- readContentsJson packageLock
      let foo =
            unNpmLockV3Resolved . plV3PkgResolved
              =<< Map.lookup
                (PackageLockV3PathKey "node_modules/" $ PackageName "foo")
                (packages pkgLockV3)
      foo `shouldBe'` Just "https://bar.npmjs.org/foo/-/foo-1.0.0.tgz"

    it' "Should parse dependency with no \"resolved\" key in package-lock.json" $ do
      let packageLock = testDir </> $(mkRelFile "absent-resolved-package-lock.json")
      pkgLockV3 <- readContentsJson packageLock
      let foo =
            unNpmLockV3Resolved . plV3PkgResolved
              =<< Map.lookup
                (PackageLockV3PathKey "node_modules/" $ PackageName "foo")
                (packages pkgLockV3)
      foo `shouldBe'` Nothing

packageLockRejectSpec :: Spec
packageLockRejectSpec =
  describe "parsing a package-lock.json that cannot be analyzed" $ do
    it "should reject a lockfile without a root entry instead of building a partial graph" $ do
      let lockfile = "{\"lockfileVersion\": 3, \"packages\": {\"node_modules/foo\": {\"version\": \"1.0.0\"}}}"
      fmap lockFileVersion (eitherDecodeStrict lockfile :: Either String PackageLockV3)
        `shouldBe` Left "Error in $: Could not find root node in package-lock.json! Is this faulty package-lock.json file?"

    it "should reject a lockfile that is not v3 compatible" $ do
      let lockfile = "{\"lockfileVersion\": 2, \"packages\": {\"\": {\"version\": \"1.0.0\"}}}"
      fmap lockFileVersion (eitherDecodeStrict lockfile :: Either String PackageLockV3)
        `shouldBe` Left "Error in $: Provided lockfile is not v3 compatible!"

simplePackageLockGraphSpec :: PackageLockV3 -> Spec
simplePackageLockGraphSpec pkgLockV3 = do
  let graph :: Graphing Dependency
      graph = buildGraph Nothing pkgLockV3

  let hasEdge :: Dependency -> Dependency -> Expectation
      hasEdge = expectEdge graph

  let hasDep :: Dependency -> Expectation
      hasDep dep = expectDep dep graph

  describe "buildGraph" $ do
    it "should include dependencies of root and workspace package as direct" $ do
      -- npm list --depth 0

      -- ├── 3@2.1.0
      -- ├── aws-sdk@2.1134.0
      -- ├── chalk@5.0.1
      -- ├── mocha@10.0.0
      -- ├── react@18.1.0
      -- └─┬ workspace-a-name@2.0.0 -> ./packages/a
      --   ├── aws-sdk@1.0.0
      --   └── commander@9.2.0

      expectDirect
        [ mkProdDep "3@2.1.0"
        , mkProdDep "aws-sdk@2.1134.0"
        , mkProdDep "react@18.1.0"
        , -- peer dep
          mkProdDep "chalk@5.0.1"
        , -- development dep
          mkDevDep "mocha@10.0.0"
        , -- from workspaces
          mkProdDep "aws-sdk@1.0.0"
        , mkProdDep "commander@9.2.0"
        ]
        graph

    it "should graph edge via top level path" $ do
      hasEdge (mkProdDep "3@2.1.0") (mkProdDep "2@1.0.2")

    it "should graph edge via vendored level path" $ do
      hasEdge (mkDevDep "log-symbols@4.1.0") (mkDevDep "chalk@4.1.2")
      hasEdge (mkProdDep "aws-sdk@1.0.0") (mkProdDep "xml2js@0.2.4")
      hasEdge (mkProdDep "xml2js@0.2.4") (mkProdDep "sax@1.2.1")

    it "should correctly graph workspace a's dependencies" $ do
      -- npm list --all --package-lock-only -- inspecting ./packages/a

      -- └─┬ workspace-a-name@2.0.0 -> ./packages/a
      --   ├─┬ aws-sdk@1.0.0
      --   │ ├─┬ xml2js@0.2.4
      --   │ │ └── sax@1.2.1 deduped
      --   │ └── xmlbuilder@9.0.7 deduped
      --   └── commander@9.2.0

      hasDep (mkProdDep "commander@9.2.0")
      hasDep (mkProdDep "aws-sdk@1.0.0")
      hasDep (mkProdDep "xml2js@0.2.4")
      hasDep (mkProdDep "xmlbuilder@9.0.7")
      hasDep (mkProdDep "sax@1.2.1")

      hasEdge (mkProdDep "aws-sdk@1.0.0") (mkProdDep "xml2js@0.2.4")
      hasEdge (mkProdDep "aws-sdk@1.0.0") (mkProdDep "xmlbuilder@9.0.7")
      hasEdge (mkProdDep "xml2js@0.2.4") (mkProdDep "sax@1.2.1")

    it "should correctly graph react's dependencies" $ do
      -- npm list --all --package-lock-only -- inspecting react

      -- ├─┬ react@18.1.0
      -- │ └─┬ loose-envify@1.4.0
      -- │   └── js-tokens@4.0.0

      expectDep (mkProdDep "react@18.1.0") graph
      expectDep (mkProdDep "loose-envify@1.4.0") graph
      expectDep (mkProdDep "js-tokens@4.0.0") graph

      hasEdge (mkProdDep "react@18.1.0") $ mkProdDep "loose-envify@1.4.0"
      hasEdge (mkProdDep "loose-envify@1.4.0") $ mkProdDep "js-tokens@4.0.0"

    it "should correctly graph 3's dependencies" $ do
      -- npm list --all --package-lock-only -- inspecting 3

      -- ├─┬ 3@2.1.0
      -- │ ├── 2@1.0.2
      -- │ ├── chunk-array@1.0.2
      -- │ └─┬ enforce-range@1.0.0
      -- │   └── 2@1.0.2 deduped

      hasDep (mkProdDep "3@2.1.0")
      hasDep (mkProdDep "2@1.0.2")
      hasDep (mkProdDep "chunk-array@1.0.2")
      hasDep (mkProdDep "enforce-range@1.0.0")

      hasEdge (mkProdDep "3@2.1.0") (mkProdDep "2@1.0.2")
      hasEdge (mkProdDep "3@2.1.0") (mkProdDep "chunk-array@1.0.2")
      hasEdge (mkProdDep "3@2.1.0") (mkProdDep "enforce-range@1.0.0")
      hasEdge (mkProdDep "enforce-range@1.0.0") (mkProdDep "2@1.0.2")

    it "should correctly graph aws-sdk@2.1134.0's dependencies" $ do
      -- npm list --all --package-lock-only -- inspecting aws-sdk@2.1124.0

      -- ├─┬ aws-sdk@2.1134.0
      -- │ ├─┬ buffer@4.9.2
      -- │ │ ├── base64-js@1.5.1
      -- │ │ ├── ieee754@1.1.13 deduped
      -- │ │ └── isarray@1.0.0
      -- │ ├── events@1.1.1
      -- │ ├── ieee754@1.1.13
      -- │ ├── jmespath@0.16.0
      -- │ ├── querystring@0.2.0
      -- │ ├── sax@1.2.1
      -- │ ├─┬ url@0.10.3
      -- │ │ ├── punycode@1.3.2
      -- │ │ └── querystring@0.2.0 deduped
      -- │ ├── uuid@3.3.2
      -- │ └─┬ xml2js@0.4.19
      -- │   ├── sax@1.2.1 deduped
      -- │   └── xmlbuilder@9.0.7

      hasDep (mkProdDep "aws-sdk@2.1134.0")
      hasDep (mkProdDep "buffer@4.9.2")
      hasDep (mkProdDep "base64-js@1.5.1")
      hasDep (mkProdDep "ieee754@1.1.13")
      hasDep (mkProdDep "isarray@1.0.0")

      hasEdge (mkProdDep "aws-sdk@2.1134.0") (mkProdDep "buffer@4.9.2")
      hasEdge (mkProdDep "buffer@4.9.2") (mkProdDep "base64-js@1.5.1")
      hasEdge (mkProdDep "buffer@4.9.2") (mkProdDep "ieee754@1.1.13")
      hasEdge (mkProdDep "buffer@4.9.2") (mkProdDep "isarray@1.0.0")

      hasDep (mkProdDep "events@1.1.1")
      hasDep (mkProdDep "jmespath@0.16.0")
      hasDep (mkProdDep "querystring@0.2.0")
      hasDep (mkProdDep "sax@1.2.1")

      hasEdge (mkProdDep "aws-sdk@2.1134.0") (mkProdDep "events@1.1.1")
      hasEdge (mkProdDep "aws-sdk@2.1134.0") (mkProdDep "ieee754@1.1.13")
      hasEdge (mkProdDep "aws-sdk@2.1134.0") (mkProdDep "jmespath@0.16.0")
      hasEdge (mkProdDep "aws-sdk@2.1134.0") (mkProdDep "querystring@0.2.0")
      hasEdge (mkProdDep "aws-sdk@2.1134.0") (mkProdDep "sax@1.2.1")

      hasDep (mkProdDep "url@0.10.3")
      hasDep (mkProdDep "punycode@1.3.2")
      hasDep (mkProdDep "querystring@0.2.0")

      hasEdge (mkProdDep "aws-sdk@2.1134.0") (mkProdDep "url@0.10.3")
      hasEdge (mkProdDep "url@0.10.3") (mkProdDep "punycode@1.3.2")
      hasEdge (mkProdDep "url@0.10.3") (mkProdDep "querystring@0.2.0")

      hasDep (mkProdDep "uuid@3.3.2")
      hasDep (mkProdDep "xml2js@0.4.19")
      hasDep (mkProdDep "xmlbuilder@9.0.7")

      hasEdge (mkProdDep "aws-sdk@2.1134.0") (mkProdDep "xml2js@0.4.19")
      hasEdge (mkProdDep "xml2js@0.4.19") (mkProdDep "sax@1.2.1")
      hasEdge (mkProdDep "xml2js@0.4.19") (mkProdDep "xmlbuilder@9.0.7")

multiLevelVendorLockGraphSpec :: PackageLockV3 -> Spec
multiLevelVendorLockGraphSpec pkgLockV3 = do
  let graph :: Graphing Dependency
      graph = buildGraph Nothing pkgLockV3

  let hasEdge :: Dependency -> Dependency -> Expectation
      hasEdge = expectEdge graph

  let hasDep :: Dependency -> Expectation
      hasDep dep = expectDep dep graph

  describe "buildGraph" $ do
    it "should include dependencies of root as direct" $ do
      expectDirect
        [ mkProdDep "express-session@1.17.3"
        , mkProdDep "log4js@6.7.0"
        ]
        graph

    it "should correctly graph dependencies resolved from multi-level vendored path" $ do
      hasDep (mkProdDep "debug@2.6.9")
      hasDep (mkProdDep "ms@2.0.0")
      hasEdge (mkProdDep "express-session@1.17.3") (mkProdDep "debug@2.6.9")
      hasEdge (mkProdDep "debug@2.6.9") (mkProdDep "ms@2.0.0")

      hasDep (mkProdDep "debug@4.3.4")
      hasDep (mkProdDep "ms@2.1.2")
      hasEdge (mkProdDep "log4js@6.7.0") (mkProdDep "debug@4.3.4")
      hasEdge (mkProdDep "debug@4.3.4") (mkProdDep "ms@2.1.2")

workspaceNestedModulePackageLockGraphSpec :: PackageLockV3 -> Spec
workspaceNestedModulePackageLockGraphSpec pkgLockV3 = do
  let graph :: Graphing Dependency
      graph = buildGraph Nothing pkgLockV3

  let hasEdge :: Dependency -> Dependency -> Expectation
      hasEdge = expectEdge graph

  let hasDep :: Dependency -> Expectation
      hasDep dep = expectDep dep graph

  describe "buildGraph" $ do
    it "should include dependencies of root and workspace package as direct" $ do
      -- └─┬ workspace-a-name@2.0.0 -> ./packages/a
      --   ├── b@2.0.0
      --   └── c@2.0.0
      expectDirect
        [ mkProdDep "b@2.0.0"
        , mkProdDep "c@2.0.0"
        ]
        graph

    it "should correctly graph b@1.0.0's dependencies (nested)" $ do
      -- └─┬ workspace-a-name@2.0.0 -> ./packages/a
      --   └─┬ b@2.0.0
      --     └── c@1.0.0

      hasDep (mkProdDep "b@2.0.0")
      hasDep (mkProdDep "c@1.0.0")
      hasEdge (mkProdDep "b@2.0.0") (mkProdDep "c@1.0.0")

workspaceNameInModulePathGraphSpec :: PackageLockV3 -> Spec
workspaceNameInModulePathGraphSpec pkgLockV3 = do
  let graph :: Graphing Dependency
      graph = buildGraph Nothing pkgLockV3

  describe "buildGraph with a workspace path that recurs in a module name" $ do
    -- The workspace "ui" vendors ui-kit, which vendors its own tslib@2; the root uses tslib@1.
    it "should resolve the vendored dependency of a module whose name contains the workspace path" $ do
      expectDirect [mkProdDep "tslib@1.14.0", mkProdDep "ui-kit@1.1.0"] graph
      expectDeps [mkProdDep "tslib@1.14.0", mkProdDep "ui-kit@1.1.0", mkProdDep "tslib@2.8.0"] graph
      expectEdge graph (mkProdDep "ui-kit@1.1.0") (mkProdDep "tslib@2.8.0")

aliasedPackageLockGraphSpec :: PackageLockV3 -> Spec
aliasedPackageLockGraphSpec pkgLockV3 = do
  let graph :: Graphing Dependency
      graph = buildGraph Nothing pkgLockV3

  let hasEdge :: Dependency -> Dependency -> Expectation
      hasEdge = expectEdge graph

  let hasDep :: Dependency -> Expectation
      hasDep dep = expectDep dep graph

  describe "buildGraph with aliased dependencies" $ do
    -- package.json: { "dependencies": { "promise-alias": "npm:is-promise@2.1.0" } }
    -- packages["node_modules/promise-alias"] = { "name": "is-promise", "version": "2.1.0", ... }
    -- "my-types" also lists "promise-alias": "*" as a peer; a plain range
    -- that consumes an installed alias does not undo it.
    it "should report an aliased direct dependency under the entry's name, not the alias" $ do
      expectDirect
        [ mkProdDep "is-promise@2.1.0"
        , mkScopedTypesDep
        , mkProdDep "parent-pkg@1.0.0"
        , mkGitForkDep
        , mkDevDep "dev-real@1.0.0"
        ]
        graph

      expectNoDepNamed "promise-alias" graph
      expectNoDepNamed "my-types" graph

    it "should graph the aliased package's own dependency under the renamed parent" $ do
      hasDep (mkProdDep "child-dep@1.0.0")
      hasEdge (mkProdDep "is-promise@2.1.0") (mkProdDep "child-dep@1.0.0")

    it "should resolve a nested aliased entry by its parent's dependency key (the alias), reporting it under its own name" $ do
      hasDep (mkProdDep "nested-real@3.0.0")
      hasEdge (mkProdDep "parent-pkg@1.0.0") (mkProdDep "nested-real@3.0.0")
      expectNoDepNamed "nested-alias" graph

    -- package.json: { "dependencies": { "my-fork": "github:me/real-pkg#abc123" } }
    -- packages["node_modules/my-fork"] = { "name": "real-pkg", "resolved": "git+ssh://...", ... }
    -- Only an "npm:" dependency spec denotes an alias; a git/tarball fork's
    -- differing "name" is not a registry package this project installed,
    -- so it stays reported under the path-key name. The root also lists
    -- "my-fork" as an "npm:" peer dependency; npm installs the production
    -- spec in its place, so that shadowed peer spec marks no alias. And
    -- "parent-pkg" reaches the same hoisted path through an "npm:" spec,
    -- but the root's git spec installed it, so it is still the fork.
    it "should report a non-alias entry (a git-spec dependency) under its path-key name, not its differing \"name\" field" $ do
      hasDep mkGitForkDep
      expectNoDepNamed "real-pkg" graph

    -- package.json: { "devDependencies": { "dev-alias": "npm:dev-real@1.0.0" } }
    -- packages["node_modules/dev-alias"] = { "name": "dev-real", "dev": true, ... }
    it "should report a dev-only aliased dependency under its entry's name, in the development environment" $ do
      hasDep (mkDevDep "dev-real@1.0.0")
      expectNoDepNamed "dev-alias" graph

aliasedWorkspacePackageLockGraphSpec :: PackageLockV3 -> Spec
aliasedWorkspacePackageLockGraphSpec pkgLockV3 = do
  let graph :: Graphing Dependency
      graph = buildGraph Nothing pkgLockV3

  describe "buildGraph with an aliased dependency inside a workspace" $ do
    -- "packages/ws" (workspace): { "dependencies": { "ws-alias": "npm:ws-real@1.0.0" } }
    -- packages["packages/ws/node_modules/ws-alias"] = { "name": "ws-real", "version": "1.0.0", ... }
    it "should resolve the workspace's own alias via its vendored path, reporting it under its entry's name" $ do
      expectDirect
        [ mkLinkStubDep "ws-pkg" "packages/ws"
        , mkProdDep "ws-real@1.0.0"
        ]
        graph

      expectNoDepNamed "ws-alias" graph

simplePackageLockScopingSpec :: PackageLockV3 -> Spec
simplePackageLockScopingSpec pkgLockV3 = do
  describe "buildGraph with target scoping (simple fixture)" $ do
    it "should only include the selected workspace's dependencies" $ do
      let graph = buildGraph (scopeTo ["packages/a"]) pkgLockV3

      expectDirect
        [ mkProdDep "aws-sdk@1.0.0"
        , mkProdDep "commander@9.2.0"
        ]
        graph

      expectDeps
        [ mkProdDep "aws-sdk@1.0.0"
        , mkProdDep "commander@9.2.0"
        , mkProdDep "xml2js@0.2.4"
        , mkProdDep "xmlbuilder@9.0.7"
        , mkProdDep "sax@1.2.1"
        ]
        graph

      expectEdge graph (mkProdDep "aws-sdk@1.0.0") (mkProdDep "xml2js@0.2.4")
      expectEdge graph (mkProdDep "xml2js@0.2.4") (mkProdDep "sax@1.2.1")

    it "should only include the root package's dependencies when only the root is selected" $ do
      let graph = buildGraph (scopeTo [""]) pkgLockV3

      expectDirect
        [ mkProdDep "3@2.1.0"
        , mkProdDep "aws-sdk@2.1134.0"
        , mkProdDep "react@18.1.0"
        , mkProdDep "chalk@5.0.1"
        , mkDevDep "mocha@10.0.0"
        ]
        graph

      expectNoDepNamed "commander" graph
      expectDep (mkProdDep "aws-sdk@2.1134.0") graph
      shouldNotHaveDep (mkProdDep "aws-sdk@1.0.0") graph
      shouldNotHaveDep (mkProdDep "xml2js@0.2.4") graph

    it "should produce the unscoped graph when all targets are selected" $
      buildGraph (scopeTo ["", "packages/a"]) pkgLockV3
        `shouldBe` buildGraph Nothing pkgLockV3

    it "should produce an empty graph when no resolved path matches a lockfile entry" $
      buildGraph (scopeTo ["packages/does-not-exist"]) pkgLockV3
        `shouldBe` Graphing.empty

    it "should produce an empty graph when no target resolved to a workspace path" $
      buildGraph (scopeTo []) pkgLockV3
        `shouldBe` Graphing.empty

workspaceLinksGraphSpec :: PackageLockV3 -> Spec
workspaceLinksGraphSpec pkgLockV3 = do
  describe "buildGraph with cross-workspace links" $ do
    it "should report link stubs as versionless deps when unscoped (pre-scoping behavior)" $ do
      let graph = buildGraph Nothing pkgLockV3

      expectDirect
        [ mkProdDep "root-only@1.0.0"
        , mkProdDep "external-a@1.0.0"
        , mkProdDep "external-b@1.0.0"
        , mkProdDep "external-c@1.0.0"
        , mkLinkStubDep "@scope/ws-a" "packages/a"
        , mkLinkStubDep "@scope/ws-b" "packages/b"
        ]
        graph

    it "should attribute a linked sibling workspace's dependencies to the selected workspace" $ do
      let graph = buildGraph (scopeTo ["packages/a"]) pkgLockV3

      expectDirect
        [ mkProdDep "external-a@1.0.0"
        , mkProdDep "external-b@1.0.0"
        ]
        graph

      expectDeps
        [ mkProdDep "external-a@1.0.0"
        , mkProdDep "external-b@1.0.0"
        , mkProdDep "transitive-b@2.0.0"
        ]
        graph

      expectEdge graph (mkProdDep "external-b@1.0.0") (mkProdDep "transitive-b@2.0.0")
      expectNoVersionlessDeps graph

    it "should handle mutually-dependent workspaces without looping" $ do
      let graph = buildGraph (scopeTo ["packages/b"]) pkgLockV3

      expectDirect
        [ mkProdDep "external-b@1.0.0"
        , mkProdDep "external-a@1.0.0"
        ]
        graph

      expectDeps
        [ mkProdDep "external-a@1.0.0"
        , mkProdDep "external-b@1.0.0"
        , mkProdDep "transitive-b@2.0.0"
        ]
        graph

      expectNoVersionlessDeps graph

    it "should not attribute sibling workspaces' dependencies to an unrelated workspace" $ do
      let graph = buildGraph (scopeTo ["packages/c"]) pkgLockV3

      expectDirect [mkProdDep "external-c@1.0.0"] graph
      expectDeps [mkProdDep "external-c@1.0.0"] graph

    it "should scope to only the root package's dependencies" $ do
      let graph = buildGraph (scopeTo [""]) pkgLockV3

      expectDirect [mkProdDep "root-only@1.0.0"] graph
      expectDeps [mkProdDep "root-only@1.0.0"] graph

    it "should produce the unscoped graph when all targets are selected" $
      buildGraph (scopeTo ["", "packages/a", "packages/b", "packages/c"]) pkgLockV3
        `shouldBe` buildGraph Nothing pkgLockV3

-- | A workspace whose lockfile entry omits the "name" field, as npm does when
-- the workspace's folder basename equals its package name. Path-based
-- selection must still scope to it (name-based matching could not).
namelessWorkspaceScopingSpec :: PackageLockV3 -> Spec
namelessWorkspaceScopingSpec pkgLockV3 = do
  describe "buildGraph with a workspace entry that has no name field" $ do
    it "should scope to the workspace by its lockfile path" $ do
      let graph = buildGraph (scopeTo ["packages/pkg-a"]) pkgLockV3

      expectDirect [mkProdDep "ws-dep@1.0.0"] graph
      expectDeps [mkProdDep "ws-dep@1.0.0"] graph

    it "should exclude the nameless workspace's dependencies when only the root is selected" $ do
      let graph = buildGraph (scopeTo [""]) pkgLockV3

      expectDirect [mkProdDep "root-dep@1.0.0"] graph
      expectDeps [mkProdDep "root-dep@1.0.0"] graph

  describe "toSourceUnit filters transitive devDeps after shrink" $ do
    let devDep = mkDevDep "dev@1.0.0"
        prodDep = mkProdDep "prod@1.0.0"
        trans1 = mkProdDep "trans1@1.0.0"
        trans2 = mkProdDep "trans2@1.0.0"

        graph :: Graphing Dependency
        graph =
          Graphing.directs [prodDep, devDep]
            <> Graphing.edges [(devDep, trans1), (trans1, trans2)]

    it "should remove transitive deps of devDeps that have no prod path" $ do
      let su = toSourceUnit False "test" graph NpmProjectType Complete []

      case sourceUnitBuild su of
        Just bu -> length (buildDependencies bu) `shouldBe` 1
        Nothing -> expectationFailure "expected a build with dependencies"

    it "should keep transitive deps of devDeps when leaveUnfiltered is True" $ do
      let su = toSourceUnit True "test" graph NpmProjectType Complete []

      case sourceUnitBuild su of
        Just bu -> length (buildDependencies bu) `shouldBe` 4
        Nothing -> expectationFailure "expected a build with dependencies"

  describe "toSourceUnit keeps no-direct graphs intact (prune gate)" $ do
    -- No direct nodes: pruneUnreachable keeps only Root, so the no-direct gate is what preserves these.
    it "keeps a graph built with only deep (no direct) nodes intact" $ do
      let graph :: Graphing Dependency
          graph = Graphing.deeps [mkProdDep "a@1.0.0", mkProdDep "b@1.0.0", mkProdDep "c@1.0.0"]

          su = toSourceUnit False "test" graph NpmProjectType Complete []

      case sourceUnitBuild su of
        Just bu -> length (buildDependencies bu) `shouldBe` 3
        Nothing -> expectationFailure "expected a build with dependencies"

-- | Scope 'buildGraph' to the given root-relative workspace paths, as
-- 'Strategy.Node.resolveNpmV3WorkspacePaths' resolves them from build
-- target names.
scopeTo :: [Text] -> Maybe (Set Text)
scopeTo = Just . Set.fromList

-- | The versionless dependency currently produced for a workspace link stub
-- (e.g. @"node_modules/ws-name": { "resolved": "packages/a", "link": true }@)
-- by the unscoped analysis.
mkLinkStubDep :: Text -> Text -> Dependency
mkLinkStubDep name path =
  Dependency NodeJSType name Nothing [path] (Set.singleton EnvProduction) mempty

-- | The entry's reported name is a scoped package ("\@types/node"), which
-- 'mkDep' cannot build from a single \"name\@version\" text (it splits on
-- \"\@\", which breaks on a leading scope marker), so this is built directly.
mkScopedTypesDep :: Dependency
mkScopedTypesDep =
  Dependency
    NodeJSType
    "@types/node"
    (Just (CEq "18.0.0"))
    ["https://registry.npmjs.org/@types/node/-/node-18.0.0.tgz"]
    (Set.singleton EnvProduction)
    mempty

-- | A non-alias dependency (a git-spec fork) reported under its path-key
-- name ("my-fork"), with its entry's own git "resolved" location; 'mkDep'
-- assumes a registry tarball location, so this is built directly.
mkGitForkDep :: Dependency
mkGitForkDep =
  Dependency
    NodeJSType
    "my-fork"
    (Just (CEq "1.0.0"))
    ["git+ssh://git@github.com/me/real-pkg.git#abc123"]
    (Set.singleton EnvProduction)
    mempty

expectNoDepNamed :: Text -> Graphing Dependency -> Expectation
expectNoDepNamed name graph =
  filter ((== name) . dependencyName) (Graphing.vertexList graph) `shouldBe` []

expectNoVersionlessDeps :: Graphing Dependency -> Expectation
expectNoVersionlessDeps graph =
  filter (isNothing . dependencyVersion) (Graphing.vertexList graph) `shouldBe` []

shouldNotHaveDep :: Dependency -> Graphing Dependency -> Expectation
shouldNotHaveDep dep graph =
  filter (== dep) (Graphing.vertexList graph) `shouldBe` []

mkProdDep :: Text -> Dependency
mkProdDep nameAtVersion = mkDep nameAtVersion (Just EnvProduction)

mkDevDep :: Text -> Dependency
mkDevDep nameAtVersion = mkDep nameAtVersion (Just EnvDevelopment)

mkDep :: Text -> Maybe DepEnvironment -> Dependency
mkDep nameAtVersion env = do
  let nameAndVersionSplit = Text.splitOn "@" nameAtVersion
      name = head nameAndVersionSplit
      version = last nameAndVersionSplit
  Dependency
    NodeJSType
    name
    (CEq <$> (Just version))
    ["https://registry.npmjs.org/" <> name <> "/-/" <> name <> "-" <> version <> ".tgz"]
    (maybe mempty Set.singleton env)
    mempty

checkGraph :: Path Abs File -> (PackageLockV3 -> Spec) -> Spec
checkGraph pathToFixture buildGraphSpec = do
  maybePkgLockV3 <- runIO $ eitherDecodeFileStrict' (toString pathToFixture)
  case maybePkgLockV3 of
    Left errMsg -> describe "packageLockV3" $ it "should parse lockfile" (expectationFailure errMsg)
    Right pkgLockV3 -> do
      buildGraphSpec pkgLockV3
