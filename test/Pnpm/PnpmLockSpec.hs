{-# LANGUAGE TemplateHaskell #-}

module Pnpm.PnpmLockSpec (
  spec,
) where

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.Set qualified as Set
import Data.String.Conversion (toString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Yaml qualified as Yaml
import DepTypes (
  DepEnvironment (EnvDevelopment, EnvProduction),
  DepType (GitType, NodeJSType, URLType),
  Dependency (..),
  VerConstraint (CEq),
 )
import GraphUtil (
  expectDep,
  expectDeps,
  expectDirect,
  expectEdge,
 )
import Graphing (Graphing)
import Graphing qualified
import Path (Abs, File, Path, mkRelFile, (</>))
import Path.IO (getCurrentDir)
import Strategy.Node.Pnpm.PnpmLock (buildGraph, parsePnpmLockfile, resolveImporterKey)
import Strategy.Node.Pnpm.Types (RegistryResolution (..), Resolution (..))
import Strategy.Node.Pnpm.V4_8 (getPkgNameVersionV5, getPkgNameVersionV6)
import Strategy.Node.Pnpm.V9 (getPkgNameVersionV9)
import Test.Hspec (Expectation, Spec, describe, expectationFailure, it, runIO, shouldBe, shouldContain, shouldNotContain)

mkProdDep :: Text -> Dependency
mkProdDep nameAtVersion = mkDep nameAtVersion (Just EnvProduction)

mkDevDep :: Text -> Dependency
mkDevDep nameAtVersion = mkDep nameAtVersion (Just EnvDevelopment)

mkBothEnvDep :: Text -> Dependency
mkBothEnvDep nameAtVersion = do
  let nameAndVersionSplit = Text.splitOn "@" nameAtVersion
      name = head nameAndVersionSplit
      version = last nameAndVersionSplit
  Dependency
    NodeJSType
    name
    (CEq <$> Just version)
    mempty
    (Set.fromList [EnvProduction, EnvDevelopment])
    mempty

mkDep :: Text -> Maybe DepEnvironment -> Dependency
mkDep nameAtVersion env = do
  let nameAndVersionSplit = Text.splitOn "@" nameAtVersion
      name = head nameAndVersionSplit
      version = last nameAndVersionSplit
  Dependency
    NodeJSType
    name
    (CEq <$> (Just version))
    mempty
    (maybe mempty Set.singleton env)
    mempty

colors :: Dependency
colors =
  Dependency
    GitType
    "git+ssh://git@github.com/Marak/colors.js"
    (Just $ CEq "6bc50e79eeaa1d87369bb3e7e608ebed18c5cf26")
    mempty
    (Set.singleton EnvProduction)
    mempty

colorsTarball :: Dependency
colorsTarball =
  Dependency
    URLType
    "https://codeload.github.com/Marak/colors.js/tar.gz/6bc50e79eeaa1d87369bb3e7e608ebed18c5cf26"
    Nothing
    mempty
    (Set.singleton EnvProduction)
    mempty

lodash :: Dependency
lodash =
  Dependency
    URLType
    "https://github.com/lodash/lodash/archive/refs/heads/master.tar.gz"
    Nothing
    mempty
    (Set.singleton EnvProduction)
    mempty

checkGraph :: Path Abs File -> (Graphing Dependency -> Spec) -> Spec
checkGraph = checkScopedGraph Nothing

-- | Like 'checkGraph', but scoping the graph to a set of workspace importer
-- keys, as 'Strategy.Node.resolvePnpmImporterKeys' would from selected build
-- targets.
checkScopedGraph :: Maybe (Set.Set Text) -> Path Abs File -> (Graphing Dependency -> Spec) -> Spec
checkScopedGraph selection pathToFixture buildGraphSpec = do
  lockFileContents <- runIO $ BS.readFile (toString pathToFixture)
  case parsePnpmLockfile lockFileContents of
    Right pnpmLock -> buildGraphSpec (buildGraph selection pnpmLock)
    Left err ->
      describe "pnpm-lock" $
        it "should parse lockfile" (expectationFailure $ toString err)

spec :: Spec
spec = do
  currentDir <- runIO getCurrentDir
  let pnpmLockPath = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-lock.yaml")
  let pnpmLockWithoutWorkspacePath = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-lock-without-workspace.yaml")

  checkGraph pnpmLockPath pnpmLockGraphSpec
  checkGraph pnpmLockWithoutWorkspacePath pnpmLockGraphWithoutWorkspaceSpec

  -- v6 format
  let pnpmLockV6 = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-lock-v6.yaml")
  let pnpmLockV6WithWorkspace = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-lock-v6-workspace.yaml")

  describe "can work with v6.0 format" $ do
    checkGraph pnpmLockV6WithWorkspace pnpmLockV6WithWorkspaceGraphSpec
    checkGraph pnpmLockV6 pnpmLockV6GraphSpec

  -- v6 format with transitive peer deps
  let pnpmLockV6WithPeers = currentDir </> $(mkRelFile "./test/Pnpm/testdata/pnpm-lock-6-transitive-peers/pnpm-lock.yaml")
  describe "can work with v6.0 format with transitive peer deps" $
    checkGraph pnpmLockV6WithPeers pnpmLockV6WithPeersSpec

  -- v9 format
  let pnpmLockV9 = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-9-project/pnpm-lock.yaml")
  -- With the advent of lockfile v9, pnpm now has its own pnpm-workspace.yaml file.
  let pnpmLockV9Workspace = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-9-workspace-project/pnpm-lock.yaml")

  let pnpmLockV9SharedDep = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-9-shared-dep/pnpm-lock.yaml")
  let pnpmLockV9LocalDep = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-9-local-dep/pnpm-lock.yaml")
  let pnpmLockV9MultiVersion = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-9-multi-version/pnpm-lock.yaml")
  let pnpmLockV9Catalogs = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-9-catalogs/pnpm-lock.yaml")

  describe "works with v9 format" $ do
    checkGraph pnpmLockV9 pnpmLockV9GraphSpec
    describe "workspace" $ checkGraph pnpmLockV9Workspace pnpmLockV9GraphSpec
    describe "shared deps" $ checkGraph pnpmLockV9SharedDep pnpmLockV9SharedDepSpec
    describe "local dep env propagation" $ checkGraph pnpmLockV9LocalDep pnpmLockV9LocalDepSpec
    describe "multi-version env labeling" $ checkGraph pnpmLockV9MultiVersion pnpmLockV9MultiVersionSpec
    describe "catalogs" $ checkGraph pnpmLockV9Catalogs pnpmLockV9CatalogsSpec

  let pnpmLockV11MultiDoc = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-11-multi-doc/pnpm-lock.yaml")
  describe "works with pnpm v11 multi-document lockfile" $
    checkGraph pnpmLockV11MultiDoc pnpmLockV11MultiDocSpec

  let pnpmLockV11Runtime = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-11-runtime/pnpm-lock.yaml")
  let pnpmLockV11RuntimeBinary = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-11-runtime-binary/pnpm-lock.yaml")
  describe "works with a devEngines.runtime entry in a pnpm lockfile" $ do
    describe "variations resolution" $ checkGraph pnpmLockV11Runtime (pnpmLockV11RuntimeSpec "node")
    describe "binary resolution" $ checkGraph pnpmLockV11RuntimeBinary (pnpmLockV11RuntimeSpec "bun")
    resolutionSpec

  -- Both lockfiles were written by `pnpm install --lockfile-only`. The first,
  -- by pnpm 11.20.0, has `"is-positive": "npmjs:^1.0.0"`,
  -- `"positive": "npmjs:is-positive@^3.1.0"`, `"is-odd": "npmjs:^3.0.1"` and
  -- `"is-even": "^1.0.0"`. The second, by pnpm 11.28.9 with
  -- `namedRegistries: {work: https://registry.npmjs.org/}`, has
  -- `"is-odd": "work:^3.0.1"`, `"use-sync-external-store": "work:1.2.0"` and
  -- `"react": "18.2.0"`, and the dev dependency
  -- `"positive": "work:is-positive@^3.1.0"`; that pnpm keys every package of
  -- the registry, transitive references and peer suffixes included, as
  -- `work:<version>`. The expected packages are those `pnpm list --depth
  -- Infinity --json` prints for each project.
  let pnpmLockV11NamedRegistries = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-11-named-registries/pnpm-lock.yaml")
  let pnpmLockV11NamedRegistriesTransitive = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-11-named-registries-transitive/pnpm-lock.yaml")
  let pnpmLockV11NamedRegistryTarball = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-11-named-registry-tarball/pnpm-lock.yaml")
  describe "named-registry packages" $ do
    checkGraph pnpmLockV11NamedRegistries pnpmLockV11NamedRegistriesSpec
    checkGraph pnpmLockV11NamedRegistriesTransitive pnpmLockV11NamedRegistriesTransitiveSpec
    checkGraph pnpmLockV11NamedRegistryTarball pnpmLockV11NamedRegistryTarballSpec

  parsePnpmLockfileSpec
  packageKeySpec

  -- Both fixtures declare sharp as an optional dependency of the project and
  -- fsevents as an optional dependency of chokidar.
  let pnpmLockV9Optional = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-9-optional-deps/pnpm-lock.yaml")
  let pnpmLockV6Optional = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-lock-v6-optional.yaml")

  describe "optional dependencies in a v9 lockfile" $
    checkGraph pnpmLockV9Optional optionalDepsSpec

  describe "optional dependencies in a v6 lockfile" $
    checkGraph pnpmLockV6Optional optionalDepsSpec

  -- Generated by pnpm 11.23.0 from a pnpm-workspace.yaml declaring
  -- registry.npmjs.org with `serverType: artifactory`, so the scoped package's
  -- npm-layout URL is kept beside its integrity, and a tarball specifier
  -- pointing at another registry's URL.
  let pnpmLockV11RegistryServerType = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-11-registry-server-type/pnpm-lock.yaml")
  describe "works with a registry package whose tarball URL is kept in the lockfile" $
    checkGraph pnpmLockV11RegistryServerType pnpmLockV11RegistryServerTypeSpec

  -- Generated by pnpm 11.23.0 from a `jsr:` specifier, which pnpm keeps under
  -- the npm.jsr.io tarball URL of JSR's `@jsr` npm scope.
  let pnpmLockV11Jsr = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-11-jsr/pnpm-lock.yaml")
  describe "works with a JSR package whose tarball URL is kept in the lockfile" $
    checkGraph pnpmLockV11Jsr pnpmLockV11JsrSpec

  -- Generated by pnpm 11.23.0 from a tarball URL that ends in `@1.2.3`, so the
  -- package's key holds a second `@` inside its URL.
  let pnpmLockV11UrlAtVersion = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-11-url-at-version/pnpm-lock.yaml")
  describe "works with a tarball URL dependency whose URL ends in @<version>" $
    checkGraph pnpmLockV11UrlAtVersion pnpmLockV11UrlAtVersionSpec

  -- Generated by pnpm 11.23.0 against a local fake registry for the `@acme`
  -- and `@octo-org` scopes. It serves `@acme/widget` at an Artifactory-layout
  -- URL, `@octo-org/widget` at a GitHub Packages-layout URL, `@acme/gadget` at
  -- a URL with the npm layout only in its query string, and `@acme/doohickey`
  -- at an npm-layout URL with a trailing slash, so pnpm keeps all four tarball
  -- URLs.
  let pnpmLockV11RegistryLayouts = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-11-registry-layouts/pnpm-lock.yaml")
  describe "works with registry packages whose tarball URL is not in npm registry layout" $
    checkGraph pnpmLockV11RegistryLayouts pnpmLockV11RegistryLayoutsSpec

  -- Generated by pnpm 11.23.0 from `"@sindresorhus/is": "npmjs:4.6.0"` with
  -- registry.npmjs.org declared with `serverType: artifactory`, so the
  -- named-registry package keeps its tarball URL.
  let pnpmLockV11NamedRegistryServerType = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-11-named-registry-server-type/pnpm-lock.yaml")
  describe "works with a named-registry package whose tarball URL is kept in the lockfile" $
    checkGraph pnpmLockV11NamedRegistryServerType pnpmLockV11NamedRegistryServerTypeSpec

  let pnpmLockV9Aliases = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-9-aliases/pnpm-lock.yaml")
  let pnpmLockV6Aliases = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-lock-v6-aliases.yaml")

  -- Both fixtures install safe-execa under the alias "execa"; the v9 one also
  -- has @isaacs/cliui requiring string-width 4.2.3 as "string-width-cjs".
  describe "aliased dependencies" $ do
    checkGraph pnpmLockV9Aliases $ \graph ->
      it "reports a v9 alias as the package its reference names" $ do
        let cliui = (mkProdDep "cliui@8.0.2"){dependencyName = "@isaacs/cliui"}
        expectDirect [cliui, mkProdDep "safe-execa@0.1.2"] graph
        expectDeps
          [ cliui
          , mkProdDep "path-name@1.0.0"
          , mkProdDep "safe-execa@0.1.2"
          , mkProdDep "string-width@4.2.3"
          , mkProdDep "string-width@5.1.2"
          ]
          graph
        expectEdge graph (mkProdDep "safe-execa@0.1.2") (mkProdDep "path-name@1.0.0")
        expectEdge graph cliui (mkProdDep "string-width@4.2.3")
        expectEdge graph cliui (mkProdDep "string-width@5.1.2")

    checkGraph pnpmLockV6Aliases $ \graph ->
      it "reports a v6 alias as the package its reference names" $ do
        expectDirect [mkProdDep "safe-execa@0.1.2"] graph
        expectDeps [mkProdDep "path-name@1.0.0", mkProdDep "safe-execa@0.1.2"] graph
        expectEdge graph (mkProdDep "safe-execa@0.1.2") (mkProdDep "path-name@1.0.0")

  let pnpmPeerContexts = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-9-peer-contexts/pnpm-lock.yaml")
  describe "unfiltered peer resolution contexts" $
    checkGraph pnpmPeerContexts $ \graph -> do
      it "keeps both peer versions in whole-workspace analysis" $ do
        expectDep (mkProdDep "peer@1.0.0") graph
        expectDep (mkDevDep "peer@2.0.0") graph
      it "combines package environments only after traversing each context" $ do
        expectDirect [mkBothEnvDep "parent@1.0.0"] graph
        expectDep (mkBothEnvDep "widget@1.0.0") graph
      it "retains both contexts' transitive edges" $ do
        expectEdge graph (mkBothEnvDep "parent@1.0.0") (mkBothEnvDep "widget@1.0.0")
        expectEdge graph (mkBothEnvDep "widget@1.0.0") (mkProdDep "peer@1.0.0")
        expectEdge graph (mkBothEnvDep "widget@1.0.0") (mkDevDep "peer@2.0.0")

  let pnpmOptionalWorkspace = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-9-optional-workspace-links/pnpm-lock.yaml")
  describe "scoped optional workspace links" $
    checkScopedGraph (Just $ Set.singleton "app") pnpmOptionalWorkspace $ \graph -> do
      optionalDepsSpec graph
      it "should follow optional links transitively and retain optional packages when pruning" $
        expectDeps
          [ mkProdDep "chokidar@3.6.0"
          , mkProdDep "sharp@0.33.0"
          , mkProdDep "readdirp@3.6.0"
          , mkProdDep "fsevents@2.3.3"
          ]
          graph

  let pnpmScopedPeerContexts = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-9-peer-contexts/pnpm-lock.yaml")
  describe "peer resolution contexts" $ do
    checkScopedGraph (Just $ Set.singleton "a") pnpmScopedPeerContexts $ \graph ->
      it "keeps only the production member's transitive peer resolution" $
        expectDeps [mkProdDep "parent@1.0.0", mkProdDep "widget@1.0.0", mkProdDep "peer@1.0.0"] graph
    checkScopedGraph (Just $ Set.singleton "b") pnpmScopedPeerContexts $ \graph ->
      it "keeps only the development member's transitive peer resolution" $
        expectDeps [mkDevDep "parent@1.0.0", mkDevDep "widget@1.0.0", mkDevDep "peer@2.0.0"] graph
    checkScopedGraph (Just $ Set.fromList ["a", "b"]) pnpmScopedPeerContexts $ \graph -> do
      it "merges package environments without leaking them across peer contexts" $
        expectDeps [mkBothEnvDep "parent@1.0.0", mkBothEnvDep "widget@1.0.0", mkProdDep "peer@1.0.0", mkDevDep "peer@2.0.0"] graph
      it "retains both contexts' edges after collapsing their reportable identities" $ do
        expectEdge graph (mkBothEnvDep "widget@1.0.0") (mkProdDep "peer@1.0.0")
        expectEdge graph (mkBothEnvDep "widget@1.0.0") (mkDevDep "peer@2.0.0")

  let environmentFixtures =
        [ currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-6-workspace-environments/pnpm-lock.yaml")
        , currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-9-workspace-environments/pnpm-lock.yaml")
        ]
  mapM_
    ( \fixture -> describe ("workspace environments: " <> toString fixture) $ do
        checkScopedGraph (Just $ Set.singleton "dev") fixture $ \graph ->
          it "propagates development through linked workspaces, cycles, and external transitives" $
            expectDeps [mkDevDep "leaf@1.0.0", mkDevDep "tail@1.0.0", mkDevDep "tool@1.0.0"] graph
        checkScopedGraph (Just $ Set.singleton "prod") fixture $ \graph ->
          it "keeps optional links production and a linked package's own dev dependencies development" $
            expectDeps [mkProdDep "leaf@1.0.0", mkProdDep "tail@1.0.0", mkDevDep "tool@1.0.0"] graph
        checkScopedGraph (Just $ Set.fromList ["dev", "prod"]) fixture $ \graph ->
          it "propagates both environments when a workspace is reached through both paths" $
            expectDeps [mkBothEnvDep "leaf@1.0.0", mkBothEnvDep "tail@1.0.0", mkDevDep "tool@1.0.0"] graph
    )
    environmentFixtures

  let allViaDev = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-9-dev-link-all-importers/pnpm-lock.yaml")
  checkScopedGraph (Just $ Set.singleton ".") allViaDev $ \graph ->
    it "retains development provenance even when links reach every importer" $
      expectDeps [mkDevDep "leaf@1.0.0"] graph

  -- Workspace scoping. The fixture has four importers: the root (colorjs),
  -- browser (left-pad, plus a link: to shared), server (is-odd -> is-number)
  -- and shared (uri-js -> punycode).
  let pnpmWorkspace = currentDir </> $(mkRelFile "test/Node/testdata/pnpm-workspaces/pnpm-lock.yaml")

  describe "workspace scoping" $ do
    describe "unscoped" $
      checkScopedGraph Nothing pnpmWorkspace $ \graph ->
        it "should merge every importer's direct dependencies" $
          expectDirect
            [ mkDevDep "colorjs@0.1.9"
            , mkProdDep "left-pad@1.3.0"
            , mkProdDep "is-odd@3.0.1"
            , mkProdDep "uri-js@4.4.1"
            ]
            graph

    describe "scoped to one member" $
      checkScopedGraph (Just $ Set.fromList ["server"]) pnpmWorkspace $ \graph -> do
        it "should keep the selected member's dependencies and their transitives" $ do
          expectDirect [mkProdDep "is-odd@3.0.1"] graph
          expectDep (mkProdDep "is-number@6.0.0") graph

        it "should drop every other importer's dependencies" $
          expectDeps [mkProdDep "is-odd@3.0.1", mkProdDep "is-number@6.0.0"] graph

    describe "scoped to a member that links to a sibling" $
      checkScopedGraph (Just $ Set.fromList ["browser"]) pnpmWorkspace $ \graph -> do
        it "should include the linked sibling's dependencies" $
          -- browser declares `@fossa-test/shared: link:../shared`, so shared's
          -- own dependencies are part of browser's result. They are reported as
          -- direct because the lockfile records no per-importer provenance.
          expectDirect [mkProdDep "left-pad@1.3.0", mkProdDep "uri-js@4.4.1"] graph

        it "should not emit the workspace link itself as a dependency" $
          expectDeps
            [ mkProdDep "left-pad@1.3.0"
            , mkProdDep "uri-js@4.4.1"
            , mkProdDep "punycode@2.3.1"
            ]
            graph

    describe "scoped to every importer" $
      checkScopedGraph (Just $ Set.fromList [".", "browser", "server", "shared"]) pnpmWorkspace $ \graph ->
        it "should match the unscoped graph" $
          expectDirect
            [ mkDevDep "colorjs@0.1.9"
            , mkProdDep "left-pad@1.3.0"
            , mkProdDep "is-odd@3.0.1"
            , mkProdDep "uri-js@4.4.1"
            ]
            graph

    describe "scoped to an importer the lockfile does not have" $
      checkScopedGraph (Just $ Set.fromList ["nonexistent"]) pnpmWorkspace $ \graph ->
        it "should report an empty graph rather than the whole workspace" $
          expectDeps [] graph

  -- Link following over a deeper workspace, see the comment in the fixture:
  -- apps/web links to libs/ui, which links to libs/core, which links back to
  -- libs/ui; apps/web also links to libs/testkit from devDependencies, and
  -- testkit carries a link: to a path with no importer. libs/orphan and the
  -- root are linked by nobody.
  let pnpmWorkspaceLinks = currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-9-workspace-links/pnpm-lock.yaml")

  describe "workspace link following" $
    checkScopedGraph (Just $ Set.fromList ["apps/web"]) pnpmWorkspaceLinks $ \graph -> do
      it "should follow a chain of links transitively" $ do
        -- is-odd is declared only by libs/core, two links away from apps/web.
        expectDep (mkProdDep "is-odd@3.0.1") graph
        expectDep (mkProdDep "is-number@6.0.0") graph

      it "should terminate on a link cycle and keep both sides" $ do
        -- libs/ui and libs/core link to each other.
        expectDep (mkProdDep "uri-js@4.4.1") graph
        expectDep (mkProdDep "is-odd@3.0.1") graph

      it "should follow a link declared under devDependencies" $
        expectDep (mkDevDep "colorjs@0.1.9") graph

      it "should exclude external links even when their suffix names an internal member" $
        -- The dangling and escaping links in libs/testkit resolve to no importer; neither
        -- libs/orphan's lodash nor the root's typescript is reachable.
        expectDeps
          [ mkProdDep "left-pad@1.3.0"
          , mkProdDep "uri-js@4.4.1"
          , mkProdDep "punycode@2.3.1"
          , mkProdDep "is-odd@3.0.1"
          , mkProdDep "is-number@6.0.0"
          , mkDevDep "colorjs@0.1.9"
          ]
          graph

  describe "resolveImporterKey" $ do
    it "should resolve a sibling link to the sibling's importer key" $
      resolveImporterKey "browser" "../shared" `shouldBe` "shared"

    it "should collapse repeated parent segments" $
      resolveImporterKey "apps/web" "../../libs/ui" `shouldBe` "libs/ui"

    it "should resolve a link back to the workspace root" $
      resolveImporterKey "browser" ".." `shouldBe` "."

    it "should preserve a parent segment outside the workspace" $
      resolveImporterKey "browser" "../../shared" `shouldBe` "../shared"

    it "should preserve repeated parent segments outside the workspace" $
      resolveImporterKey "." "../../shared" `shouldBe` "../../shared"

    it "should collapse ordinary segments after leaving the workspace" $
      resolveImporterKey "browser" "../../outside/../shared" `shouldBe` "../shared"

    it "should resolve a link relative to the root importer" $
      resolveImporterKey "." "packages/a" `shouldBe` "packages/a"

-- Pins the non-happy paths of parsePnpmLockfile.
parsePnpmLockfileSpec :: Spec
parsePnpmLockfileSpec = describe "parsePnpmLockfile" $ do
  it "rejects the stream when a document fails to parse" $
    case parsePnpmLockfile (BS8.pack invalidFirstDoc) of
      Left err -> toString err `shouldContain` "malformed lockfile document"
      Right _ -> expectationFailure "expected a malformed-document error"

  it "unions the graphs of documents that define the same package" $
    case parsePnpmLockfile (BS8.pack collidingDocs) of
      Left err -> expectationFailure (toString err)
      Right lockfiles -> do
        let graph = buildGraph Nothing lockfiles
        -- Each document is processed as its own inventory, so the later
        -- document's edges survive the union.
        expectEdge graph (mkDep "a@1.0.0" Nothing) (mkDep "b@2.0.0" Nothing)

  it "rejects a stream whose documents disagree on lockfileVersion" $
    case parsePnpmLockfile (BS8.pack mixedVersionDocs) of
      Left err -> toString err `shouldContain` "inconsistent lockfileVersions"
      Right _ -> expectationFailure "expected an inconsistent-version error"

  it "rejects versions that share a constructor but differ in raw version" $
    case parsePnpmLockfile (BS8.pack sameConstructorVersionMismatchDocs) of
      Left err -> toString err `shouldContain` "inconsistent lockfileVersions"
      Right _ -> expectationFailure "expected an inconsistent-version error"

  it "rejects a stream with more than two documents" $
    case parsePnpmLockfile (BS8.pack threeDocumentDocs) of
      Left err -> toString err `shouldContain` "more than two YAML documents"
      Right _ -> expectationFailure "expected a too-many-documents error"

-- | The name and version each lockfile format's key parser reads from a
-- @packages@ key: every reported pnpm dependency gets both from there.
packageKeySpec :: Spec
packageKeySpec = describe "package keys" $ do
  describe "v5: /name/version" $ do
    it "reads an unscoped key" $ getPkgNameVersionV5 "/pkg-a/1.0.0" `shouldBe` Just ("pkg-a", "1.0.0")
    it "reads a scoped key with a peer suffix" $ getPkgNameVersionV5 "/@babel/plugin-syntax-jsx/7.18.6_@babel+core@7.19.0" `shouldBe` Just ("@babel/plugin-syntax-jsx", "7.18.6_@babel+core@7.19.0")
    it "rejects a key without the leading slash" $ getPkgNameVersionV5 "pkg-a/1.0.0" `shouldBe` Nothing
    it "rejects a key without a version" $ getPkgNameVersionV5 "/pkg-a" `shouldBe` Nothing
  describe "v6 to v8: /name@version" $ do
    it "reads an unscoped key" $ getPkgNameVersionV6 "/pkg-a@1.0.0" `shouldBe` Just ("pkg-a", "1.0.0")
    it "reads a scoped key with peer suffixes" $ getPkgNameVersionV6 "/@clerk/nextjs@4.22.1(next@13.4.10)(react@18.2.0)" `shouldBe` Just ("@clerk/nextjs", "4.22.1(next@13.4.10)(react@18.2.0)")
    it "rejects a key without the leading slash" $ getPkgNameVersionV6 "pkg-a@1.0.0" `shouldBe` Nothing
    it "rejects a key without a version" $ getPkgNameVersionV6 "/pkg-a" `shouldBe` Nothing
  describe "v9: name@version" $ do
    it "reads an unscoped key" $ getPkgNameVersionV9 "pkg-a@1.0.0" `shouldBe` Just ("pkg-a", "1.0.0")
    it "reads a key with a leading slash" $ getPkgNameVersionV9 "/pkg-a@1.0.0" `shouldBe` Just ("pkg-a", "1.0.0")
    it "reads a scoped key with a peer suffix" $ getPkgNameVersionV9 "@angular/core@1.0.0(babel@1.0.0)" `shouldBe` Just ("@angular/core", "1.0.0(babel@1.0.0)")
    it "rejects a key without a version" $ getPkgNameVersionV9 "pkg-a" `shouldBe` Nothing

-- A document that is valid YAML but not a valid lockfile fails the whole parse.
invalidFirstDoc :: String
invalidFirstDoc =
  unlines
    [ "notALockfile: {}"
    , "---"
    , "lockfileVersion: '9.0'"
    , "importers:"
    , "  .:"
    , "    dependencies:"
    , "      express:"
    , "        specifier: 4.18.2"
    , "        version: 4.18.2"
    , "packages:"
    , "  express@4.18.2:"
    , "    resolution: {integrity: sha512-xxxxxxxxxx==}"
    ]

collidingDocs :: String
collidingDocs =
  unlines
    [ "lockfileVersion: '9.0'"
    , "packages:"
    , "  a@1.0.0:"
    , "    resolution: {integrity: sha512-old==}"
    , "---"
    , "lockfileVersion: '9.0'"
    , "packages:"
    , "  a@1.0.0:"
    , "    resolution: {integrity: sha512-new==}"
    , "    dependencies:"
    , "      b: 2.0.0"
    , "  b@2.0.0:"
    , "    resolution: {integrity: sha512-b==}"
    ]

-- Three valid v9 documents. pnpm writes one or two documents — an env
-- lockfile and a project lockfile (https://pnpm.io/lockfile) — so this stream
-- is not pnpm output and must be rejected.
threeDocumentDocs :: String
threeDocumentDocs =
  unlines
    [ "lockfileVersion: '9.0'"
    , "packages:"
    , "  a@1.0.0:"
    , "    resolution: {integrity: sha512-a==}"
    , "---"
    , "lockfileVersion: '9.0'"
    , "packages:"
    , "  b@1.0.0:"
    , "    resolution: {integrity: sha512-b==}"
    , "---"
    , "lockfileVersion: '9.0'"
    , "packages:"
    , "  c@1.0.0:"
    , "    resolution: {integrity: sha512-c==}"
    ]

-- A v6 document followed by a v9 document.
mixedVersionDocs :: String
mixedVersionDocs =
  unlines
    [ "lockfileVersion: '6.0'"
    , "packages:"
    , "  /a@1.0.0:"
    , "    resolution: {integrity: sha512-old==}"
    , "---"
    , "lockfileVersion: '9.0'"
    , "packages:"
    , "  a@1.0.0:"
    , "    resolution: {integrity: sha512-b==}"
    ]

-- Both documents classify as the same variant (LockfileV678), but the raw
-- lockfileVersions differ, so the stream must still be rejected.
sameConstructorVersionMismatchDocs :: String
sameConstructorVersionMismatchDocs =
  unlines
    [ "lockfileVersion: '6.0'"
    , "packages:"
    , "  /a@1.0.0:"
    , "    resolution: {integrity: sha512-old==}"
    , "---"
    , "lockfileVersion: '8.0'"
    , "packages:"
    , "  /a@1.0.0:"
    , "    resolution: {integrity: sha512-b==}"
    ]

optionalDepsSpec :: Graphing Dependency -> Spec
optionalDepsSpec graph = do
  it "should report the project's own optional dependencies as direct" $
    expectDirect [mkProdDep "chokidar@3.6.0", mkProdDep "sharp@0.33.0"] graph

  it "should connect a package's optional dependencies to it" $ do
    expectEdge graph (mkProdDep "chokidar@3.6.0") (mkProdDep "readdirp@3.6.0")
    expectEdge graph (mkProdDep "chokidar@3.6.0") (mkProdDep "fsevents@2.3.3")
    expectDep (mkProdDep "fsevents@2.3.3") graph

pnpmLockGraphSpec :: Graphing Dependency -> Spec
pnpmLockGraphSpec graph = do
  let hasEdge :: Dependency -> Dependency -> Expectation
      hasEdge = expectEdge graph

  describe "buildGraph with workspaces" $ do
    it "should include dependencies of root and workspace package as direct" $ do
      expectDirect
        [ mkProdDep "aws-sdk@2.1148.0"
        , colors
        , lodash
        , mkDevDep "react@18.1.0"
        , mkProdDep "glob@8.0.3" -- promoted from local package
        , mkProdDep "chokidar@1.0.0" -- promoted from nested local package
        , -- from workspace-a-name@2.0.0
          mkProdDep "aws-sdk@1.0.0"
        , mkProdDep "commander@9.2.0"
        ]
        graph

    it "should include all relevant edges and deps for example@1.0.0" $ do
      -- aws-sdk 2.1148.0
      -- ├─┬ buffer 4.9.2
      -- │ ├── base64-js 1.5.1
      -- │ ├── ieee754 1.1.13
      -- │ └── isarray 1.0.0
      -- ├── events 1.1.1
      -- ├── ieee754 1.1.13
      -- ├── jmespath 0.16.0
      -- ├── querystring 0.2.0
      -- ├── sax 1.2.1
      -- ├─┬ url 0.10.3
      -- │ ├── punycode 1.3.2
      -- │ └── querystring 0.2.0
      -- ├── uuid 8.0.0
      -- └─┬ xml2js 0.4.19
      --   ├── sax 1.2.1
      --   └── xmlbuilder 9.0.7
      hasEdge (mkProdDep "aws-sdk@2.1148.0") (mkProdDep "buffer@4.9.2")
      hasEdge (mkProdDep "buffer@4.9.2") (mkProdDep "base64-js@1.5.1")
      hasEdge (mkProdDep "buffer@4.9.2") (mkProdDep "ieee754@1.1.13")
      hasEdge (mkProdDep "buffer@4.9.2") (mkProdDep "isarray@1.0.0")

      hasEdge (mkProdDep "aws-sdk@2.1148.0") (mkProdDep "events@1.1.1")
      hasEdge (mkProdDep "aws-sdk@2.1148.0") (mkProdDep "ieee754@1.1.13")
      hasEdge (mkProdDep "aws-sdk@2.1148.0") (mkProdDep "jmespath@0.16.0")
      hasEdge (mkProdDep "aws-sdk@2.1148.0") (mkProdDep "sax@1.2.1")
      hasEdge (mkProdDep "aws-sdk@2.1148.0") (mkProdDep "url@0.10.3")

      hasEdge (mkProdDep "url@0.10.3") (mkProdDep "punycode@1.3.2")
      hasEdge (mkProdDep "url@0.10.3") (mkProdDep "querystring@0.2.0")
      hasEdge (mkProdDep "url@0.10.3") (mkProdDep "punycode@1.3.2")
      hasEdge (mkProdDep "url@0.10.3") (mkProdDep "querystring@0.2.0")

      hasEdge (mkProdDep "aws-sdk@2.1148.0") (mkProdDep "uuid@8.0.0")
      hasEdge (mkProdDep "aws-sdk@2.1148.0") (mkProdDep "xml2js@0.4.19")

      hasEdge (mkProdDep "xml2js@0.4.19") (mkProdDep "sax@1.2.1")
      hasEdge (mkProdDep "xml2js@0.4.19") (mkProdDep "xmlbuilder@9.0.7")
      -- example-local-pkg 1.0.0
      -- └─┬ glob 8.0.3
      --   ├── fs.realpath 1.0.0
      --   ├─┬ inflight 1.0.6
      --   │ ├─┬ once 1.4.0
      --   │ │ └── wrappy 1.0.2
      --   │ └── wrappy 1.0.2
      --   ├── inherits 2.0.4
      --   ├─┬ minimatch 5.1.0
      --   │ └─┬ brace-expansion 2.0.1
      --   │   └── balanced-match 1.0.2
      --   └─┬ once 1.4.0
      --     └── wrappy 1.0.2
      hasEdge (mkProdDep "glob@8.0.3") (mkProdDep "fs.realpath@1.0.0")
      hasEdge (mkProdDep "glob@8.0.3") (mkProdDep "inflight@1.0.6")

      hasEdge (mkProdDep "inflight@1.0.6") (mkProdDep "once@1.4.0")
      hasEdge (mkProdDep "inflight@1.0.6") (mkProdDep "wrappy@1.0.2")

      hasEdge (mkProdDep "once@1.4.0") (mkProdDep "wrappy@1.0.2")

      hasEdge (mkProdDep "glob@8.0.3") (mkProdDep "inherits@2.0.4")
      hasEdge (mkProdDep "glob@8.0.3") (mkProdDep "minimatch@5.1.0")

      hasEdge (mkProdDep "minimatch@5.1.0") (mkProdDep "brace-expansion@2.0.1")
      hasEdge (mkProdDep "brace-expansion@2.0.1") (mkProdDep "balanced-match@1.0.2")

      hasEdge (mkProdDep "glob@8.0.3") (mkProdDep "once@1.4.0")
      hasEdge (mkProdDep "once@1.4.0") (mkProdDep "wrappy@1.0.2")
      -- react 18.1.0
      -- └─┬ loose-envify 1.4.0
      --   └── js-tokens 4.0.0
      hasEdge (mkDevDep "react@18.1.0") (mkDevDep "loose-envify@1.4.0")
      hasEdge (mkDevDep "loose-envify@1.4.0") (mkDevDep "js-tokens@4.0.0")

    it "should include all relevant edges and deps for workspace-a-name@2.0.0" $ do
      -- workspace-a-name@2.0.0 /Users/user/Work/upstream/example-projects/javascript/pnpm/packages/a
      -- dependencies:
      -- aws-sdk 1.0.0
      -- ├─┬ xml2js 0.2.4
      -- │ └── sax 1.2.1
      -- └── xmlbuilder 15.1.1
      -- commander 9.2.0
      hasEdge (mkProdDep "aws-sdk@1.0.0") (mkProdDep "xml2js@0.2.4")
      hasEdge (mkProdDep "aws-sdk@1.0.0") (mkProdDep "xmlbuilder@15.1.1")
      hasEdge (mkProdDep "xml2js@0.2.4") (mkProdDep "sax@1.2.1")

pnpmLockGraphWithoutWorkspaceSpec :: Graphing Dependency -> Spec
pnpmLockGraphWithoutWorkspaceSpec graph = do
  let hasEdge :: Dependency -> Dependency -> Expectation
      hasEdge = expectEdge graph

  describe "buildGraph without workspaces" $ do
    it "should include dependencies of root and workspace package as direct" $ do
      expectDirect [mkProdDep "react@18.1.0"] graph

    it "should include all relevant edges and deps" $ do
      -- react 18.1.0
      -- └─┬ loose-envify 1.4.0
      --   └── js-tokens 4.0.0
      hasEdge (mkProdDep "react@18.1.0") (mkProdDep "loose-envify@1.4.0")
      hasEdge (mkProdDep "loose-envify@1.4.0") (mkProdDep "js-tokens@4.0.0")

pnpmLockV6WithWorkspaceGraphSpec :: Graphing Dependency -> Spec
pnpmLockV6WithWorkspaceGraphSpec graph = do
  let hasEdge :: Dependency -> Dependency -> Expectation
      hasEdge = expectEdge graph

  describe "buildGraph with workspaces" $ do
    it "should include dependencies of root and workspace package as direct" $ do
      expectDirect
        [ mkProdDep "aws-sdk@2.1148.0"
        , colorsTarball
        , lodash
        , mkProdDep "chalk@5.3.0"
        , mkDevDep "react@18.1.0"
        , -- from workspace package
          mkProdDep "aws-sdk@1.0.0"
        , mkProdDep "commander@9.2.0"
        ]
        graph

    it "should include all relevant edges and deps for example@1.0.0" $ do
      -- aws-sdk 2.1148.0
      -- ├─┬ buffer 4.9.2
      -- │ ├── base64-js 1.5.1
      -- │ ├── ieee754 1.1.13
      -- │ └── isarray 1.0.0
      -- ├── events 1.1.1
      -- ├── ieee754 1.1.13
      -- ├── jmespath 0.16.0
      -- ├── querystring 0.2.0
      -- ├── sax 1.2.1
      -- ├─┬ url 0.10.3
      -- │ ├── punycode 1.3.2
      -- │ └── querystring 0.2.0
      -- ├── uuid 8.0.0
      -- └─┬ xml2js 0.4.19
      --   ├── sax 1.2.1
      --   └── xmlbuilder 9.0.7
      hasEdge (mkProdDep "aws-sdk@2.1148.0") (mkProdDep "buffer@4.9.2")
      hasEdge (mkProdDep "buffer@4.9.2") (mkProdDep "base64-js@1.5.1")
      hasEdge (mkProdDep "buffer@4.9.2") (mkProdDep "ieee754@1.1.13")
      hasEdge (mkProdDep "buffer@4.9.2") (mkProdDep "isarray@1.0.0")

      hasEdge (mkProdDep "aws-sdk@2.1148.0") (mkProdDep "events@1.1.1")
      hasEdge (mkProdDep "aws-sdk@2.1148.0") (mkProdDep "ieee754@1.1.13")
      hasEdge (mkProdDep "aws-sdk@2.1148.0") (mkProdDep "jmespath@0.16.0")
      hasEdge (mkProdDep "aws-sdk@2.1148.0") (mkProdDep "sax@1.2.1")
      hasEdge (mkProdDep "aws-sdk@2.1148.0") (mkProdDep "url@0.10.3")

      hasEdge (mkProdDep "url@0.10.3") (mkProdDep "punycode@1.3.2")
      hasEdge (mkProdDep "url@0.10.3") (mkProdDep "querystring@0.2.0")
      hasEdge (mkProdDep "url@0.10.3") (mkProdDep "punycode@1.3.2")
      hasEdge (mkProdDep "url@0.10.3") (mkProdDep "querystring@0.2.0")

      hasEdge (mkProdDep "aws-sdk@2.1148.0") (mkProdDep "uuid@8.0.0")
      hasEdge (mkProdDep "aws-sdk@2.1148.0") (mkProdDep "xml2js@0.4.19")

      hasEdge (mkProdDep "xml2js@0.4.19") (mkProdDep "sax@1.3.0")
      hasEdge (mkProdDep "xml2js@0.4.19") (mkProdDep "xmlbuilder@9.0.7")

      -- -- react 18.1.0
      -- -- └─┬ loose-envify 1.4.0
      -- --   └── js-tokens 4.0.0
      hasEdge (mkDevDep "react@18.1.0") (mkDevDep "loose-envify@1.4.0")
      hasEdge (mkDevDep "loose-envify@1.4.0") (mkDevDep "js-tokens@4.0.0")

    it "should include all relevant edges and deps for workspace package" $ do
      -- workspace: packages/a
      -- dependencies:
      -- aws-sdk 1.0.0
      -- ├─┬ xml2js 0.2.4
      -- │ └── sax 1.2.1
      -- └── xmlbuilder 15.1.1
      -- commander 9.2.0
      hasEdge (mkProdDep "aws-sdk@1.0.0") (mkProdDep "xml2js@0.2.4")
      hasEdge (mkProdDep "aws-sdk@1.0.0") (mkProdDep "xmlbuilder@15.1.1")
      hasEdge (mkProdDep "xml2js@0.2.4") (mkProdDep "sax@1.3.0")

pnpmLockV6WithPeersSpec :: Graphing Dependency -> Spec
pnpmLockV6WithPeersSpec graph = do
  describe "Pnpm lock V6 with transitive peer deps" $
    do
      let hasEdge :: Dependency -> Dependency -> Expectation
          hasEdge = expectEdge graph

      it "Should include the transitive dep that has a peer" $
        hasEdge (mkDevDep "listr2@3.14.0") (mkDevDep "enquirer@2.4.1")

pnpmLockV6GraphSpec :: Graphing Dependency -> Spec
pnpmLockV6GraphSpec graph = do
  let hasEdge :: Dependency -> Dependency -> Expectation
      hasEdge = expectEdge graph

  describe "buildGraph" $ do
    it "should mark direct dependencies of project as direct" $ do
      expectDirect
        [ mkProdDep "aws-sdk@2.1148.0"
        , colorsTarball
        , lodash
        , mkProdDep "chalk@5.3.0"
        , mkDevDep "react@18.1.0"
        ]
        graph

    it "should include all relevant edges and deps" $ do
      -- aws-sdk 2.1148.0
      -- ├─┬ buffer 4.9.2
      -- │ ├── base64-js 1.5.1
      -- │ ├── ieee754 1.1.13
      -- │ └── isarray 1.0.0
      -- ├── events 1.1.1
      -- ├── ieee754 1.1.13
      -- ├── jmespath 0.16.0
      -- ├── querystring 0.2.0
      -- ├── sax 1.2.1
      -- ├─┬ url 0.10.3
      -- │ ├── punycode 1.3.2
      -- │ └── querystring 0.2.0
      -- ├── uuid 8.0.0
      -- └─┬ xml2js 0.4.19
      --   ├── sax 1.2.1
      --   └── xmlbuilder 9.0.7
      hasEdge (mkProdDep "aws-sdk@2.1148.0") (mkProdDep "buffer@4.9.2")
      hasEdge (mkProdDep "buffer@4.9.2") (mkProdDep "base64-js@1.5.1")
      hasEdge (mkProdDep "buffer@4.9.2") (mkProdDep "ieee754@1.1.13")
      hasEdge (mkProdDep "buffer@4.9.2") (mkProdDep "isarray@1.0.0")

      hasEdge (mkProdDep "aws-sdk@2.1148.0") (mkProdDep "events@1.1.1")
      hasEdge (mkProdDep "aws-sdk@2.1148.0") (mkProdDep "ieee754@1.1.13")
      hasEdge (mkProdDep "aws-sdk@2.1148.0") (mkProdDep "jmespath@0.16.0")
      hasEdge (mkProdDep "aws-sdk@2.1148.0") (mkProdDep "sax@1.2.1")
      hasEdge (mkProdDep "aws-sdk@2.1148.0") (mkProdDep "url@0.10.3")

      hasEdge (mkProdDep "url@0.10.3") (mkProdDep "punycode@1.3.2")
      hasEdge (mkProdDep "url@0.10.3") (mkProdDep "querystring@0.2.0")
      hasEdge (mkProdDep "url@0.10.3") (mkProdDep "punycode@1.3.2")
      hasEdge (mkProdDep "url@0.10.3") (mkProdDep "querystring@0.2.0")

      hasEdge (mkProdDep "aws-sdk@2.1148.0") (mkProdDep "uuid@8.0.0")
      hasEdge (mkProdDep "aws-sdk@2.1148.0") (mkProdDep "xml2js@0.4.19")

      hasEdge (mkProdDep "xml2js@0.4.19") (mkProdDep "sax@1.2.1")
      hasEdge (mkProdDep "xml2js@0.4.19") (mkProdDep "xmlbuilder@9.0.7")

      -- react 18.1.0
      -- └─┬ loose-envify 1.4.0
      --   └── js-tokens 4.0.0
      hasEdge (mkDevDep "react@18.1.0") (mkDevDep "loose-envify@1.4.0")
      hasEdge (mkDevDep "loose-envify@1.4.0") (mkDevDep "js-tokens@4.0.0")

pnpmLockV9GraphSpec :: Graphing Dependency -> Spec
pnpmLockV9GraphSpec graph = do
  let hasEdge :: Dependency -> Dependency -> Expectation
      hasEdge = expectEdge graph

  describe "buildGraph" $ do
    it "should mark direct dependencies of project as direct" $ do
      expectDirect
        [ mkProdDep "uri-js@4.4.1"
        , mkDevDep "colorjs@0.1.9"
        , mkDevDep "xml2js@0.6.2"
        ]
        graph

    it "should build edges" $ do
      -- uri-js 4.4.1
      -- └── punycode 2.3.1
      -- colors 0.1.9
      -- xml2js 0.6.2
      -- ├── sax 1.4.4
      -- └── xmlbuilder 11.0.1
      hasEdge (mkProdDep "uri-js@4.4.1") (mkProdDep "punycode@2.3.1")
      hasEdge (mkDevDep "xml2js@0.6.2") (mkDevDep "sax@1.4.4")
      hasEdge (mkDevDep "xml2js@0.6.2") (mkDevDep "xmlbuilder@11.0.1")

pnpmLockV9SharedDepSpec :: Graphing Dependency -> Spec
pnpmLockV9SharedDepSpec graph = do
  let hasEdge :: Dependency -> Dependency -> Expectation
      hasEdge = expectEdge graph

  describe "buildGraph with shared deps" $ do
    it "should mark direct dependencies of project as direct" $ do
      expectDirect
        [ mkProdDep "uri-js@4.4.1"
        , mkDevDep "xml2js@0.6.2"
        ]
        graph

    it "should build edges with correct environments" $ do
      -- sax is reachable from both prod (uri-js) and dev (xml2js) -- gets both
      hasEdge (mkProdDep "uri-js@4.4.1") (mkBothEnvDep "sax@1.4.4")
      hasEdge (mkDevDep "xml2js@0.6.2") (mkBothEnvDep "sax@1.4.4")
      -- punycode is prod-only (via uri-js)
      hasEdge (mkProdDep "uri-js@4.4.1") (mkProdDep "punycode@2.3.1")
      -- xmlbuilder is dev-only (via xml2js)
      hasEdge (mkDevDep "xml2js@0.6.2") (mkDevDep "xmlbuilder@11.0.1")

-- Bug 2 regression: transitive deps of a local (file:) package must inherit
-- the environment from the importer that depends on it, even though the
-- local package node itself is removed from the final graph.
pnpmLockV9LocalDepSpec :: Graphing Dependency -> Spec
pnpmLockV9LocalDepSpec graph = do
  let hasEdge :: Dependency -> Dependency -> Expectation
      hasEdge = expectEdge graph

  describe "buildGraph with local dep" $ do
    it "should not include the local package in the final graph" $ do
      -- local-pkg is UserType and should be removed by withoutLocalPackages
      expectDirect
        [ mkProdDep "express@4.18.2"
        ]
        graph

    it "should propagate prod environment through local package to transitive deps" $ do
      -- express is a transitive dep of local-pkg (prod) — must be prod
      expectDep (mkProdDep "express@4.18.2") graph
      -- body-parser is a transitive dep of express — must also be prod
      expectDep (mkProdDep "body-parser@1.20.1") graph
      hasEdge (mkProdDep "express@4.18.2") (mkProdDep "body-parser@1.20.1")

-- Regression for multi-document pnpm-lock.yaml (pnpm v11+): the env lockfile
-- (first document) declares a lockfileVersion just like the project document,
-- so it parses as a valid lockfile. Unioning every document must (a) keep the
-- project graph — the env document's @.@ importer must not shadow the
-- project's — and (b) report the env document's config dependencies, which
-- exist only there.
pnpmLockV11MultiDocSpec :: Graphing Dependency -> Spec
pnpmLockV11MultiDocSpec graph = do
  let hasEdge :: Dependency -> Dependency -> Expectation
      hasEdge = expectEdge graph

  describe "buildGraph with multi-document lockfile" $ do
    it "should report the project graph and the env document's config dependencies as direct" $
      expectDirect
        [ mkProdDep "express@4.18.2" -- project document, promoted from local-pkg
        , mkProdDep "pnpm-config-plugin@1.0.0" -- env document, config dependency
        ]
        graph

    it "should not report the package manager itself as a dependency" $
      Graphing.vertexList graph `shouldNotContain` [mkProdDep "pnpm@12.3.4"]

    it "should keep the project graph's transitive deps and edges" $ do
      expectDep (mkProdDep "body-parser@1.20.1") graph
      hasEdge (mkProdDep "express@4.18.2") (mkProdDep "body-parser@1.20.1")

pnpmLockV11RuntimeSpec :: Text -> Graphing Dependency -> Spec
pnpmLockV11RuntimeSpec runtime graph =
  describe "buildGraph with a <runtime>@runtime package" $ do
    it "should report the project's dependencies" $
      expectDirect [mkProdDep "express@4.18.2"] graph

    it "should not report the pinned runtime as a dependency" $
      map dependencyName (Graphing.vertexList graph) `shouldNotContain` [runtime]

pnpmLockV11NamedRegistriesSpec :: Graphing Dependency -> Spec
pnpmLockV11NamedRegistriesSpec graph =
  it "reports a package resolved through a named registry under its own version" $ do
    expectDirect
      [ mkProdDep "is-even@1.0.0"
      , mkProdDep "is-odd@3.0.1"
      , mkProdDep "is-positive@1.0.0"
      , mkProdDep "is-positive@3.1.0"
      ]
      graph
    expectDeps
      [ mkProdDep "is-even@1.0.0"
      , mkProdDep "is-odd@0.1.2"
      , mkProdDep "is-number@3.0.0"
      , mkProdDep "kind-of@3.2.2"
      , mkProdDep "is-buffer@1.1.6"
      , mkProdDep "is-odd@3.0.1"
      , mkProdDep "is-number@6.0.0"
      , mkProdDep "is-positive@1.0.0"
      , mkProdDep "is-positive@3.1.0"
      ]
      graph
    expectEdge graph (mkProdDep "is-odd@3.0.1") (mkProdDep "is-number@6.0.0")
    expectEdge graph (mkProdDep "is-even@1.0.0") (mkProdDep "is-odd@0.1.2")

-- pnpm 11.20.0 wrote this lockfile with @namedRegistries: {work: https://registry.yarnpkg.com/}@.
-- The tarball is on another host, so pnpm writes its URL next to the integrity hash, as it
-- always does for @gh:@ packages. @pnpm list@ reports is-positive 1.0.0.
pnpmLockV11NamedRegistryTarballSpec :: Graphing Dependency -> Spec
pnpmLockV11NamedRegistryTarballSpec graph =
  it "reports a named-registry package with a tarball URL as an npm package" $
    expectDirect
      [ mkProdDep "is-odd@3.0.1"
      , mkProdDep "is-positive@1.0.0"
      ]
      graph

pnpmLockV11NamedRegistriesTransitiveSpec :: Graphing Dependency -> Spec
pnpmLockV11NamedRegistriesTransitiveSpec graph =
  it "follows named-registry references to transitive and peer dependencies" $ do
    expectDirect
      [ mkProdDep "is-odd@3.0.1"
      , mkProdDep "react@18.2.0"
      , mkProdDep "use-sync-external-store@1.2.0"
      , mkDevDep "is-positive@3.1.0"
      ]
      graph
    expectDeps
      [ mkProdDep "is-odd@3.0.1"
      , mkProdDep "is-number@6.0.0"
      , mkProdDep "react@18.2.0"
      , mkProdDep "loose-envify@1.4.0"
      , mkProdDep "js-tokens@4.0.0"
      , mkProdDep "use-sync-external-store@1.2.0"
      , mkDevDep "is-positive@3.1.0"
      ]
      graph
    expectEdge graph (mkProdDep "is-odd@3.0.1") (mkProdDep "is-number@6.0.0")
    expectEdge graph (mkProdDep "react@18.2.0") (mkProdDep "loose-envify@1.4.0")
    expectEdge graph (mkProdDep "loose-envify@1.4.0") (mkProdDep "js-tokens@4.0.0")
    expectEdge graph (mkProdDep "use-sync-external-store@1.2.0") (mkProdDep "react@18.2.0")

-- | The 'Resolution' parser on its own: a binary carries an @integrity@ key
-- like a registry resolution does, so it must be recognised by its @type@
-- before the registry shape is tried.
resolutionSpec :: Spec
resolutionSpec =
  describe "Resolution parser" $ do
    let parseResolution :: BS.ByteString -> Either String Resolution
        parseResolution = either (Left . show) Right . Yaml.decodeEither'
    it "should read a variations resolution as a binary" $
      parseResolution "{type: variations, variants: []}" `shouldBe` Right BinaryResolve

    it "should read a binary resolution with an integrity as a binary, not a registry resolution" $
      parseResolution "{type: binary, integrity: sha256-abc=, url: https://example.com/node.tar.gz}" `shouldBe` Right BinaryResolve

    it "should still read a registry resolution" $
      parseResolution "{integrity: sha512-abc==}" `shouldBe` Right (RegistryResolve (RegistryResolution "sha512-abc=="))

-- Expected registry packages are those `pnpm list --json --prod` reports for
-- the fixture: @sindresorhus/is 4.6.0 is a registry package although its
-- resolution carries a tarball URL. pnpm list reports the tarball specifier as
-- is-number 7.0.0, taken from the snapshot's `version`, resolved to its yarnpkg
-- URL; its key holds that URL in place of a version, so pnpm's own `parse()`
-- reads it as a tarball, and so it is reported by its URL.
pnpmLockV11RegistryServerTypeSpec :: Graphing Dependency -> Spec
pnpmLockV11RegistryServerTypeSpec graph = do
  let sindresorhusIs = (mkProdDep "is@4.6.0"){dependencyName = "@sindresorhus/is"}
      isNumberTarball =
        Dependency
          URLType
          "https://registry.yarnpkg.com/is-number/-/is-number-7.0.0.tgz"
          Nothing
          mempty
          (Set.singleton EnvProduction)
          mempty

  it "should report a registry package with a tarball URL as the registry package" $
    expectDirect
      [ sindresorhusIs
      , mkProdDep "is-odd@3.0.1"
      , isNumberTarball
      ]
      graph

  it "should report every package once, the registry package not by its tarball URL" $ do
    expectDeps
      [ sindresorhusIs
      , mkProdDep "is-odd@3.0.1"
      , mkProdDep "is-number@6.0.0"
      , isNumberTarball
      ]
      graph
    expectEdge graph (mkProdDep "is-odd@3.0.1") (mkProdDep "is-number@6.0.0")

-- `pnpm list --json --prod` reports @std/encoding from @jsr/std__encoding
-- 1.0.10, resolved to npm.jsr.io, beside is-odd 3.0.1 and is-number 6.0.0
-- from registry.npmjs.org. The JSR package is not on npmjs, so it is reported
-- by its URL.
pnpmLockV11JsrSpec :: Graphing Dependency -> Spec
pnpmLockV11JsrSpec graph = do
  let jsrTarball =
        Dependency
          URLType
          "https://npm.jsr.io/~/11/@jsr/std__encoding/1.0.10.tgz"
          Nothing
          mempty
          (Set.singleton EnvProduction)
          mempty

  it "should report the JSR package by its tarball URL" $
    expectDirect [jsrTarball, mkProdDep "is-odd@3.0.1"] graph

  it "should report every package once" $ do
    expectDeps [jsrTarball, mkProdDep "is-odd@3.0.1", mkProdDep "is-number@6.0.0"] graph
    expectEdge graph (mkProdDep "is-odd@3.0.1") (mkProdDep "is-number@6.0.0")

-- `pnpm list --json --prod` reports local-widget 1.2.3, resolved to its
-- tarball URL, with is-odd 3.0.1 and is-number 6.0.0 below it. The URL is not a
-- registry, so local-widget is reported by its URL, and its dependencies stay
-- attached to it.
pnpmLockV11UrlAtVersionSpec :: Graphing Dependency -> Spec
pnpmLockV11UrlAtVersionSpec graph = do
  let widgetTarball =
        Dependency
          URLType
          "http://127.0.0.1:8765/dl/local-widget@1.2.3"
          Nothing
          mempty
          (Set.singleton EnvProduction)
          mempty

  it "should report the tarball dependency by its URL" $
    expectDirect [widgetTarball] graph

  it "should keep the tarball dependency's own dependencies" $ do
    expectDeps [widgetTarball, mkProdDep "is-odd@3.0.1", mkProdDep "is-number@6.0.0"] graph
    expectEdge graph widgetTarball (mkProdDep "is-odd@3.0.1")
    expectEdge graph (mkProdDep "is-odd@3.0.1") (mkProdDep "is-number@6.0.0")

-- `pnpm list --json --prod` reports @acme/widget, @acme/gadget,
-- @acme/doohickey and @octo-org/widget 1.0.0, each resolved to its fake-registry URL, with is-odd
-- 3.0.1 and is-number 6.0.0 below them. No URL path is in npm registry
-- layout, and npmjs doesn't have these packages, so all are reported by URL.
pnpmLockV11RegistryLayoutsSpec :: Graphing Dependency -> Spec
pnpmLockV11RegistryLayoutsSpec graph = do
  let urlDep url = Dependency URLType url Nothing mempty (Set.singleton EnvProduction) mempty
      artifactory = urlDep "http://127.0.0.1:8766/@acme/widget/-/@acme/widget-1.0.0.tgz"
      queryString = urlDep "http://127.0.0.1:8766/download?path=/@acme/gadget/-/gadget-1.0.0.tgz"
      trailingSlash = urlDep "http://127.0.0.1:8766/@acme/doohickey/-/doohickey-1.0.0.tgz/"
      githubPackages = urlDep "http://127.0.0.1:8766/download/@octo-org/widget/1.0.0/e9323ea62ce027650190a40ec0f0dcccce0bf3da"

  it "should report each package by its tarball URL" $
    expectDirect [artifactory, queryString, trailingSlash, githubPackages] graph

  it "should keep each package's own dependencies" $ do
    expectDeps [artifactory, queryString, trailingSlash, githubPackages, mkProdDep "is-odd@3.0.1", mkProdDep "is-number@6.0.0"] graph
    expectEdge graph artifactory (mkProdDep "is-odd@3.0.1")
    expectEdge graph queryString (mkProdDep "is-odd@3.0.1")
    expectEdge graph trailingSlash (mkProdDep "is-odd@3.0.1")
    expectEdge graph githubPackages (mkProdDep "is-odd@3.0.1")
    expectEdge graph (mkProdDep "is-odd@3.0.1") (mkProdDep "is-number@6.0.0")

-- `pnpm list --json --prod` reports @sindresorhus/is 4.6.0.
pnpmLockV11NamedRegistryServerTypeSpec :: Graphing Dependency -> Spec
pnpmLockV11NamedRegistryServerTypeSpec graph =
  it "should report the named-registry package by name and version" $
    expectDeps [(mkProdDep "is@4.6.0"){dependencyName = "@sindresorhus/is"}] graph

-- Bug 3 regression: when two workspace packages depend on different versions
-- of the same package (one prod, one dev), each version must receive only its
-- own environment label — not both.
pnpmLockV9MultiVersionSpec :: Graphing Dependency -> Spec
pnpmLockV9MultiVersionSpec graph = do
  describe "buildGraph with multi-version deps" $ do
    it "should label each version with only its own environment" $ do
      -- sax@1.2.1 is prod-only (from app-a)
      expectDep (mkProdDep "sax@1.2.1") graph
      -- sax@1.4.4 is dev-only (from app-b)
      expectDep (mkDevDep "sax@1.4.4") graph

pnpmLockV9CatalogsSpec :: Graphing Dependency -> Spec
pnpmLockV9CatalogsSpec graph = do
  let hasEdge :: Dependency -> Dependency -> Expectation
      hasEdge = expectEdge graph

  describe "buildGraph with catalogs" $ do
    it "should resolve default-catalog and named-catalog specifiers to their declared versions" $ do
      -- uri-js and colorjs resolve through the `default` catalog (catalog:).
      -- react resolves through `react19`; xml2js resolves through `testing`.
      -- punycode is a non-catalog direct dep sitting alongside catalog-resolved
      -- ones to confirm regular resolution is unaffected.
      expectDirect
        [ mkProdDep "uri-js@4.4.1" -- catalog: (default), prod
        , mkProdDep "react@19.0.0" -- catalog:react19, prod
        , mkProdDep "punycode@2.3.1" -- non-catalog direct dep
        , mkDevDep "colorjs@0.1.9" -- catalog: (default), dev env preserved
        , mkDevDep "xml2js@0.6.2" -- catalog:testing, dev env preserved
        ]
        graph

    it "should build edges through catalog-resolved deps" $ do
      hasEdge (mkProdDep "uri-js@4.4.1") (mkProdDep "punycode@2.3.1")
      hasEdge (mkDevDep "xml2js@0.6.2") (mkDevDep "sax@1.4.4")
      hasEdge (mkDevDep "xml2js@0.6.2") (mkDevDep "xmlbuilder@11.0.1")

    it "should hydrate transitive deps of catalog-resolved parents with the parent's environment" $ do
      -- sax and xmlbuilder are only reachable via xml2js (dev catalog dep);
      -- they must inherit dev rather than default to prod or no-env.
      expectDep (mkDevDep "sax@1.4.4") graph
      expectDep (mkDevDep "xmlbuilder@11.0.1") graph
