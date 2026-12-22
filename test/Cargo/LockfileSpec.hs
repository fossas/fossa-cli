{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Cargo.LockfileSpec (
  spec,
) where

import Control.Effect.Diagnostics (errorBoundary)
import Control.Effect.Lift (sendIO)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.String.Conversion (toString, toText)
import Data.Text (Text)
import Data.Text qualified as Text
import DepTypes
import Diag.Result (Result (..), renderSuccess)
import Effect.Logger (renderIt)
import GraphUtil
import Graphing qualified
import Path (Abs, Dir, Path, mkRelDir, mkRelFile, toFilePath, (</>))
import Path.IO (makeAbsolute)
import Strategy.Cargo
import Strategy.Cargo.Lock (
  CargoDependency (..),
  CargoLock (..),
  DepKind (..),
  LocalPackage (..),
  ManifestAnalysis (..),
  WorkspaceMember (..),
  analyzeManifests,
  enumerateWorkspaceMembers,
  lockfileToDeps,
  lockfileToMetadata,
  parseCargoLock,
  parseDependencyString,
  reqSatisfies,
  unresolvableDeps,
 )
import System.Directory (createDirectoryIfMissing)
import Test.Effect (EffectStack, expectationFailure', it', itWithTempDir', shouldBe', shouldContain', shouldMatchList', shouldNotContain', shouldSatisfy')
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)
import Types (GraphBreadth (Partial))

registrySource :: Text
registrySource = "registry+https://github.com/rust-lang/crates.io-index"

nullKind :: NodeDepKind
nullKind = NodeDepKind Nothing Nothing

devKind :: Text -> NodeDepKind
devKind k = NodeDepKind (Just k) Nothing

mkPkgId :: Text -> Text -> PackageId
mkPkgId name ver = PackageId name ver registrySource

mkDep :: Text -> Text -> DepType -> [DepEnvironment] -> Dependency
mkDep name version depType envs = Dependency depType name (Just $ CEq version) [] (Set.fromList envs) Map.empty

-- | Slash-folded dir path without trailing separator — the canonical form for
-- dependency source URLs, mirroring Strategy.Cargo.Lock.normalizedDirPath.
normalizedDirPath :: Path Abs Dir -> Text
normalizedDirPath dir =
  let p = Text.replace "\\" "/" (toText (toFilePath dir))
   in fromMaybe p (Text.stripSuffix "/" p)

-- | Mirrors Strategy.Cargo.Lock's fileUrl (pkgIdentity): cargo emits
-- "file:///C:/..." on a Windows drive path, whose normalized path has no
-- leading slash; add it so POSIX and Windows agree.
fileUrlPath :: Path Abs Dir -> Text
fileUrlPath dir =
  let p = normalizedDirPath dir
   in if "/" `Text.isPrefixOf` p then p else "/" <> p

sourceUrl :: Text -> Path Abs Dir -> Text
sourceUrl prefix dir = prefix <> fileUrlPath dir

-- | Directory of a unique-named local path package in the manifest analysis.
localPathDir :: ManifestAnalysis -> Text -> Maybe (Path Abs Dir)
localPathDir analysis name =
  case filter ((== name) . localPackageName) (manifestLocalPackages analysis) of
    [p] -> Just (localPackageDir p)
    _ -> Nothing

-- | Escape a string for embedding in a TOML basic string. Backslashes are
-- escaped first so the quote-escape backslash is not doubled again.
tomlEscape :: Text -> Text
tomlEscape t = Text.replace "\"" "\\\"" (Text.replace "\\" "\\\\" t)

spec :: Spec
spec = do
  memberEnumerationSpecs
  kindAnalysisSpecs
  workspacePathSpecs
  reqSatisfiesSpecs
  unresolvableDepsSpecs
  resolutionSpecs
  sourceSuffixSpecs
  goldenConversionSpecs
  propagationSpecs
  lockfileEdgeCaseSpecs

-- ===========================================================================
-- Workspace member enumeration

memberEnumerationSpecs :: Spec
memberEnumerationSpecs =
  describe "workspace member enumeration" $ do
    it' "a single crate (no [workspace]) is its own sole member" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/single_crate")
      ms <- enumerateWorkspaceMembers root
      ms `shouldBe'` [WorkspaceMember "solo" root]

    it' "a virtual workspace expands members = [\"crates/*\"]" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/virtual_ws")
      ms <- enumerateWorkspaceMembers root
      let alphaDir = root </> $(mkRelDir "crates/alpha")
          betaDir = root </> $(mkRelDir "crates/beta")
      ms `shouldBe'` [WorkspaceMember "alpha" alphaDir, WorkspaceMember "beta" betaDir]

    it' "a workspace with members and default-members enumerates all members" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/default_ws")
      ms <- enumerateWorkspaceMembers root
      let alphaDir = root </> $(mkRelDir "crates/alpha")
          betaDir = root </> $(mkRelDir "crates/beta")
          gammaDir = root </> $(mkRelDir "crates/gamma")
      ms
        `shouldBe'` [ WorkspaceMember "alpha" alphaDir
                    , WorkspaceMember "beta" betaDir
                    , WorkspaceMember "gamma" gammaDir
                    ]

    it' "a workspace whose members glob matches the root does not duplicate the root member" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/rootmember_ws")
      ms <- enumerateWorkspaceMembers root
      ms `shouldBe'` [WorkspaceMember "rootee" root]

    it' "a workspace exclude entry prunes the manifest search" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/exclude_ws")
      ms <- enumerateWorkspaceMembers root
      let appDir = root </> $(mkRelDir "crates/app")
      ms `shouldBe'` [WorkspaceMember "app" appDir]

    it' "an explicitly listed member beats an exclude entry naming the same path" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/excluded_member_ws")
      ms <- enumerateWorkspaceMembers root
      let legacyDir = root </> $(mkRelDir "crates/legacy")
      ms `shouldBe'` [WorkspaceMember "legacy" legacyDir]

    it' "an out-of-tree member entry is resolved from the workspace root" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/out_of_tree/ws")
      siblingRoot <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/out_of_tree/sibling")
      ms <- enumerateWorkspaceMembers root
      ms `shouldBe'` [WorkspaceMember "sibling" siblingRoot]

    it' "a '**' member glob matches nested directories" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/starstar_ws")
      ms <- enumerateWorkspaceMembers root
      let alphaDir = root </> $(mkRelDir "crates/alpha")
          betaDir = root </> $(mkRelDir "crates/nested/beta")
      ms `shouldBe'` [WorkspaceMember "alpha" alphaDir, WorkspaceMember "beta" betaDir]

    it' "the manifest walk does not descend into a target/ directory" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/target_skip_ws")
      ms <- enumerateWorkspaceMembers root
      let appDir = root </> $(mkRelDir "crates/app")
      ms `shouldBe'` [WorkspaceMember "app" appDir]
      analysis <- analyzeManifests root ms
      case parseCargoLock targetSkipLock of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          let meta = lockfileToMetadata lock ms analysis
              graph = buildGraph False meta
              serdeDep = mkDep "serde" "1.0.100" CargoType [EnvProduction]
          expectDeps' [serdeDep] graph
          map dependencyName (Graphing.directList graph) `shouldNotContain'` ["vendored_stray"]

    it' "a brace member entry expands, and an unresolvable entry warns" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/brace_ws")
      result <- errorBoundary $ enumerateWorkspaceMembers root
      case result of
        Failure _ _ -> expectationFailure' "expected member enumeration to succeed with a warning"
        Success ws ms -> do
          let aDir = root </> $(mkRelDir "crates/a")
              bDir = root </> $(mkRelDir "crates/b")
          ms `shouldBe'` [WorkspaceMember "a" aDir, WorkspaceMember "b" bDir]
          case renderSuccess ws mempty of
            Nothing -> expectationFailure' "expected an unresolvable-member warning"
            Just rendered ->
              renderIt rendered
                `shouldSatisfy'` Text.isInfixOf "member entry 'ghost_dir' did not resolve to a manifest with a [package] table"

-- ===========================================================================
-- Per-member dependency-kind derivation

kindAnalysisSpecs :: Spec
kindAnalysisSpecs =
  describe "manifest dependency-kind analysis" $ do
    it' "derives prod/dev/build kinds, renames, workspace inheritance, target tables, and path deps" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/kind_ws")
      ms <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root ms
      let km = depKindMap analysis
          myLocalExpected = root </> $(mkRelDir "crates/libs/my_local")
          kinds k = Map.lookup k km
      kinds ("app", "serde") `shouldBe'` Just (Set.singleton DepProd)
      kinds ("app", "dual") `shouldBe'` Just (Set.fromList [DepProd, DepBuild, DepDev])
      kinds ("app", "cc") `shouldBe'` Just (Set.singleton DepBuild)
      kinds ("app", "approx") `shouldBe'` Just (Set.singleton DepDev)
      -- a dep under [target.'cfg(unix)'.dev-dependencies].
      kinds ("app", "unixtool") `shouldBe'` Just (Set.singleton DepDev)
      kinds ("app", "shared") `shouldBe'` Just (Set.singleton DepProd)
      kinds ("app", "mystery") `shouldBe'` Just (Set.singleton DepProd)
      kinds ("app", "foo") `shouldBe'` Just (Set.singleton DepProd)
      -- a non-member path dep is recorded with a resolved absolute directory.
      kinds ("app", "my_local") `shouldBe'` Just (Set.singleton DepProd)
      localPathDir analysis "my_local" `shouldBe'` Just myLocalExpected
      manifestWarnings analysis `shouldContain'` ["Cargo manifest dependency 'mystery' uses workspace inheritance but no matching [workspace.dependencies] entry was found; classified as Production."]

-- | A lockfile for the 'target_skip_ws' workspace: the member's only
-- dependency is a registry crate; nothing in "target/" appears.
targetSkipLock :: Text
targetSkipLock =
  "version = 3\n"
    <> "\n[[package]]\nname = \"app\"\nversion = \"0.1.0\"\ndependencies = [\"serde 1.0.100\"]\n"
    <> "\n[[package]]\nname = \"serde\"\nversion = \"1.0.100\"\nsource = \"registry+https://github.com/rust-lang/crates.io-index\"\nchecksum = \"abcd\"\n"

-- | A lockfile whose member references "ghost", a crate with no [[package]]
-- entry in the lockfile.
phantomDepLock :: Text
phantomDepLock =
  "version = 3\n"
    <> "\n[[package]]\nname = \"solo\"\nversion = \"0.1.0\"\ndependencies = [\"serde 1.0.100\", \"ghost 9.9.9\"]\n"
    <> "\n[[package]]\nname = \"serde\"\nversion = \"1.0.100\"\nsource = \"registry+https://github.com/rust-lang/crates.io-index\"\nchecksum = \"abcd\"\n"

-- ===========================================================================
-- Workspace-inherited path dependencies and renamed deps

wsPathDepLock :: Text
wsPathDepLock =
  "version = 3\n"
    <> "\n[[package]]\nname = \"app\"\nversion = \"0.1.0\"\ndependencies = [\"wslib\"]\n"
    <> "\n[[package]]\nname = \"wslib\"\nversion = \"0.1.0\"\n"

workspacePathSpecs :: Spec
workspacePathSpecs =
  describe "workspace-inherited path dependencies" $ do
    it' "an inherited path dep resolves relative to the workspace root and becomes an implicit member" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/ws_path_dep_ws")
      members <- enumerateWorkspaceMembers root
      let appDir = root </> $(mkRelDir "crates/app")
          wslibDir = root </> $(mkRelDir "libs/wslib")
      members `shouldBe'` [WorkspaceMember "app" appDir, WorkspaceMember "wslib" wslibDir]
      analysis <- analyzeManifests root members
      localPathDir analysis "wslib" `shouldBe'` Just wslibDir
      Map.lookup ("app", "wslib") (depKindMap analysis) `shouldBe'` Just (Set.singleton DepProd)

    it' "a renamed workspace dep maps to the declared package and its version req" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/ws_path_dep_ws")
      members <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root members
      Map.lookup ("app", "serde") (depKindMap analysis) `shouldBe'` Just (Set.singleton DepProd)
      Map.lookup ("app", "serde") (depKindReqs analysis) `shouldBe'` Just [("1.0", DepProd)]

    it' "a missing workspace dep under dev-dependencies warns as Development" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/ws_path_dep_ws")
      members <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root members
      Map.lookup ("app", "mystery") (depKindMap analysis) `shouldBe'` Just (Set.singleton DepDev)
      manifestWarnings analysis
        `shouldContain'` [ "Cargo manifest dependency 'mystery' uses workspace inheritance but no matching [workspace.dependencies] entry was found; classified as Development."
                         ]

    it' "an inherited path dep becomes a path+file:// workspace member package" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/ws_path_dep_ws")
      members <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root members
      case parseCargoLock wsPathDepLock of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          let appDir = root </> $(mkRelDir "crates/app")
              wslibDir = root </> $(mkRelDir "libs/wslib")
              appPid = PackageId "app" "0.1.0" (sourceUrl "path+file://" appDir)
              wslibPid = PackageId "wslib" "0.1.0" (sourceUrl "path+file://" wslibDir)
              meta = lockfileToMetadata lock members analysis
              expected =
                CargoMetadata
                  [ Package "app" "0.1.0" appPid Nothing Nothing [] Nothing
                  , Package "wslib" "0.1.0" wslibPid Nothing Nothing [] Nothing
                  ]
                  [appPid, wslibPid]
                  ( Resolve
                      [ ResolveNode appPid [NodeDependency wslibPid [nullKind]]
                      , ResolveNode wslibPid []
                      ]
                  )
          unresolvableDeps lock `shouldBe'` []
          meta `shouldBe'` expected

-- ===========================================================================
-- Cargo version-requirement matching (reqSatisfies)

reqSatisfiesSpecs :: Spec
reqSatisfiesSpecs =
  describe "reqSatisfies" $ do
    it "a bare (caret) requirement uses Cargo caret semantics" $ do
      reqSatisfies "0.12" "0.12.1" `shouldBe` True
      reqSatisfies "0.12" "0.13.0" `shouldBe` False
      -- Cargo's ^0.0.5 is an exact match (=0.0.5), not a range up to 0.0.6.
      reqSatisfies "0.0.5" "0.0.5" `shouldBe` True
      reqSatisfies "0.0.5" "0.0.6" `shouldBe` False

    it "a tilde requirement allows patch updates only" $ do
      reqSatisfies "~1.2" "1.2.9" `shouldBe` True
      reqSatisfies "~1.2" "1.3.0" `shouldBe` False

    it "= with missing components is a range over the declared parts" $ do
      reqSatisfies "=1.2" "1.2.0" `shouldBe` True
      reqSatisfies "=1.2" "1.2.1" `shouldBe` True
      reqSatisfies "=1.2" "1.3.0" `shouldBe` False
      reqSatisfies "=1" "1.0.0" `shouldBe` True
      reqSatisfies "=1" "1.9.9" `shouldBe` True
      reqSatisfies "=1" "2.0.0" `shouldBe` False
      reqSatisfies "=1.2.3" "1.2.3" `shouldBe` True
      reqSatisfies "=1.2.3" "1.2.4" `shouldBe` False

    it ">= and < use the zero-padded lower bound for partial versions" $ do
      reqSatisfies ">=1.2" "1.9.9" `shouldBe` True
      reqSatisfies ">=1.2" "1.2.0" `shouldBe` True
      reqSatisfies ">=1.2" "1.1.9" `shouldBe` False
      reqSatisfies ">=1" "1.0.0" `shouldBe` True
      reqSatisfies ">=1" "0.9.9" `shouldBe` False
      reqSatisfies "<2" "1.9.9" `shouldBe` True
      reqSatisfies "<2" "2.0.0" `shouldBe` False
      reqSatisfies "<1.2" "1.2.0" `shouldBe` False
      reqSatisfies "<1.2" "1.1.9" `shouldBe` True

    it "a comma-joined requirement is an AND of its parts" $ do
      reqSatisfies "1.2, <1.2.5" "1.2.3" `shouldBe` True
      reqSatisfies "1.2, <1.2.5" "1.2.9" `shouldBe` False

    it "an unparseable requirement or resolved version is a non-match" $ do
      reqSatisfies "bogus" "1.0.0" `shouldBe` False
      reqSatisfies "1.2, nonsense" "1.2.3" `shouldBe` False
      reqSatisfies "1.0" "not-a-version" `shouldBe` False

    it "> and <= with missing components bump the next declared part" $ do
      reqSatisfies ">1.2" "1.2.1" `shouldBe` False
      reqSatisfies ">1.2" "1.2.0" `shouldBe` False
      reqSatisfies ">1.2" "1.3.0" `shouldBe` True
      reqSatisfies ">1" "1.9.9" `shouldBe` False
      reqSatisfies ">1" "2.0.0" `shouldBe` True
      reqSatisfies ">1.2.3" "1.2.4" `shouldBe` True
      reqSatisfies ">1.2.3" "1.2.3" `shouldBe` False
      reqSatisfies "<=1.2" "1.2.0" `shouldBe` True
      reqSatisfies "<=1.2" "1.2.1" `shouldBe` True
      reqSatisfies "<=1.2" "1.3.0" `shouldBe` False
      reqSatisfies "<=1" "1.9.9" `shouldBe` True
      reqSatisfies "<=1" "2.0.0" `shouldBe` False
      reqSatisfies "<=1.2.3" "1.2.3" `shouldBe` True
      reqSatisfies "<=1.2.3" "1.2.4" `shouldBe` False

    it "partial > compares only its declared fields and admits prereleases via another comparator" $ do
      reqSatisfies ">1.2, >=1.3.0-alpha" "1.3.0-beta" `shouldBe` True
      reqSatisfies ">1, >=2.0.0-alpha" "2.0.0-alpha" `shouldBe` True
      reqSatisfies ">1.2" "1.3.0-beta" `shouldBe` False
      reqSatisfies ">1.2" "1.3.0" `shouldBe` True
      reqSatisfies ">1.2" "1.2.5" `shouldBe` False

    it "an explicit caret matches with Cargo caret bounds" $ do
      reqSatisfies "^1.2" "1.9.9" `shouldBe` True
      reqSatisfies "^1.2" "2.0.0" `shouldBe` False
      reqSatisfies "^1" "1.9.9" `shouldBe` True
      reqSatisfies "^1" "2.0.0" `shouldBe` False
      reqSatisfies "^0.2.3" "0.2.9" `shouldBe` True
      reqSatisfies "^0.2.3" "0.3.0" `shouldBe` False

    it "whitespace after operators and around commas is allowed" $ do
      reqSatisfies ">= 1.2" "1.9.9" `shouldBe` True
      reqSatisfies ">= 1.2" "1.1.0" `shouldBe` False
      reqSatisfies "< 2" "1.9.9" `shouldBe` True
      reqSatisfies "< 2" "2.0.0" `shouldBe` False
      reqSatisfies "^ 1.2" "1.9.9" `shouldBe` True
      reqSatisfies "^ 1.2" "2.0.0" `shouldBe` False
      reqSatisfies ">= 1.2, < 1.5" "1.4.0" `shouldBe` True
      reqSatisfies ">= 1.2, < 1.5" "1.5.0" `shouldBe` False

    it "wildcard requirements match the documented ranges" $ do
      reqSatisfies "*" "0.0.1" `shouldBe` True
      reqSatisfies "*" "9.9.9" `shouldBe` True
      reqSatisfies "1.*" "1.9.9" `shouldBe` True
      reqSatisfies "1.*" "2.0.0" `shouldBe` False
      reqSatisfies "1.2.*" "1.2.9" `shouldBe` True
      reqSatisfies "1.2.*" "1.3.0" `shouldBe` False
      reqSatisfies "0.*" "0.9.0" `shouldBe` True
      reqSatisfies "0.*" "1.0.0" `shouldBe` False
      reqSatisfies "1.x" "1.9.9" `shouldBe` True
      reqSatisfies "1.x" "2.0.0" `shouldBe` False
      reqSatisfies "1.X" "1.9.9" `shouldBe` True
      reqSatisfies "1.2.X" "1.2.9" `shouldBe` True
      reqSatisfies "1.2.X" "1.3.0" `shouldBe` False
      reqSatisfies "*" "1.2.3-beta" `shouldBe` False

    it "zero-major caret requirements follow the Cargo part-count table" $ do
      reqSatisfies "^0" "0.9.9" `shouldBe` True
      reqSatisfies "^0" "1.0.0" `shouldBe` False
      reqSatisfies "^0.0" "0.0.5" `shouldBe` True
      reqSatisfies "^0.0" "0.1.0" `shouldBe` False
      reqSatisfies "^0.0.5" "0.0.5" `shouldBe` True
      reqSatisfies "^0.0.5" "0.0.6" `shouldBe` False

    it "a requirement without a prerelease never matches a prerelease resolution" $ do
      reqSatisfies "=1.2.3" "1.2.3-beta" `shouldBe` False
      reqSatisfies "1.2.3" "1.2.3-beta" `shouldBe` False
      reqSatisfies "1.2.3-beta" "1.2.3-beta" `shouldBe` True
      reqSatisfies "1.2.3-beta" "1.2.3-rc" `shouldBe` True
      reqSatisfies "1.2.3-beta" "1.2.3" `shouldBe` True
      reqSatisfies "1.2.3-beta" "1.2.4" `shouldBe` True
      reqSatisfies "1.2.3-beta" "1.2.3-alpha" `shouldBe` False
      reqSatisfies "1.2.3-beta" "1.2.4-alpha" `shouldBe` False
      reqSatisfies "1.2.3-beta" "1.2.3-beta.1" `shouldBe` True
      reqSatisfies "1.2.3-beta.1" "1.2.3-beta" `shouldBe` False

    it "an exact prerelease requirement matches only that version" $ do
      reqSatisfies "=1.2.3-beta" "1.2.3-beta" `shouldBe` True
      reqSatisfies "=1.2.3-beta" "1.2.3-rc" `shouldBe` False
      reqSatisfies "=1.2.3-beta" "1.2.3" `shouldBe` False
      reqSatisfies "=1.2.3-alpha.3" "1.2.3-alpha.3" `shouldBe` True
      reqSatisfies "=1.2.3-alpha.3" "1.2.3-alpha.2" `shouldBe` False
      reqSatisfies "=1.2.3-alpha.3" "1.2.3-alpha.10" `shouldBe` False

    it "prerelease bounds use SemVer ordering for numeric and textual identifiers" $ do
      reqSatisfies ">=1.2.3-alpha.2" "1.2.3-alpha.10" `shouldBe` True
      reqSatisfies ">=1.2.3-alpha.2" "1.2.3-alpha.1" `shouldBe` False
      reqSatisfies ">=1.2.3-1" "1.2.3-alpha" `shouldBe` True
      reqSatisfies "<1.2.3-beta" "1.2.3-alpha" `shouldBe` True
      reqSatisfies "<1.2.3-beta" "1.2.3-rc" `shouldBe` False
      reqSatisfies ">=1.2.3-beta, <1.2.5" "1.2.3-rc" `shouldBe` True
      reqSatisfies ">=1.2.3-beta, <1.2.5" "1.2.3-alpha" `shouldBe` False
      reqSatisfies "1.2.3-beta" "1.2.3-beta+build.1" `shouldBe` True
      reqSatisfies "1.2.3-beta+build.1" "1.2.3-beta" `shouldBe` True

-- ===========================================================================
-- Unresolvable dependency references (phantom vertices)

unresolvableDepsSpecs :: Spec
unresolvableDepsSpecs =
  describe "unresolvable lockfile references" $ do
    it "a member dep on a crate absent from the lock is reported, others are not" $ do
      let lockText =
            "version = 3\n"
              <> "\n[[package]]\nname = \"solo\"\nversion = \"0.1.0\"\ndependencies = [\"present 1.0.0\", \"missing_crate 2.5.0\"]\n"
              <> "\n[[package]]\nname = \"present\"\nversion = \"1.0.0\"\nsource = \"registry+https://github.com/rust-lang/crates.io-index\"\nchecksum = \"cc\"\n"
      case parseCargoLock lockText of
        Left err -> expectationFailure ("parseCargoLock failed: " ++ show err)
        Right lock -> unresolvableDeps lock `shouldBe` ["missing_crate"]
    it' "a dep matching no [[package]] entry is omitted, not turned into a phantom vertex" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/single_crate")
      members <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root members
      case parseCargoLock phantomDepLock of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          unresolvableDeps lock `shouldBe'` ["ghost"]
          let soloPid = PackageId "solo" "0.1.0" (sourceUrl "path+file://" root)
              serdePid = mkPkgId "serde" "1.0.100"
              meta = lockfileToMetadata lock members analysis
          meta
            `shouldBe'` CargoMetadata
              [ Package "solo" "0.1.0" soloPid Nothing Nothing [] Nothing
              , Package "serde" "1.0.100" serdePid Nothing Nothing [] (Just registrySource)
              ]
              [soloPid]
              ( Resolve
                  [ ResolveNode soloPid [NodeDependency serdePid [nullKind]]
                  , ResolveNode serdePid []
                  ]
              )
          let allDeps = concatMap resolveNodeDeps (resolvedNodes $ metadataResolve meta)
          filter ((== "") . pkgIdSource . nodePkg) allDeps `shouldBe'` []

-- ===========================================================================
-- Source-suffixed dependency entries

sourceSuffixLock :: Text
sourceSuffixLock =
  "version = 3\n"
    <> "\n[[package]]\nname = \"app\"\nversion = \"0.1.0\"\ndependencies = [\"foo 1.2.3 (git+https://example.com/repo#abc1234)\"]\n"
    <> "\n[[package]]\nname = \"foo\"\nversion = \"1.2.3\"\nsource = \"git+https://example.com/repo#abc1234\"\n"

sourceSuffixSpecs :: Spec
sourceSuffixSpecs =
  describe "source-suffixed dependencies entries" $ do
    it "strips a trailing parenthesized source suffix before splitting" $ do
      parseDependencyString "foo 1.2.3 (git+https://example.com/repo#abc1234)"
        `shouldBe` CargoDependency "foo" (Just "1.2.3") (Just "git+https://example.com/repo#abc1234")

    it' "a source-suffixed entry resolves to its [[package]] without omission or phantom" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/source_suffix")
      members <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root members
      case parseCargoLock sourceSuffixLock of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          unresolvableDeps lock `shouldBe'` []
          let appPid = PackageId "app" "0.1.0" (sourceUrl "path+file://" root)
              fooPid = PackageId "foo" "1.2.3" "git+https://example.com/repo"
              meta = lockfileToMetadata lock members analysis
              expected =
                CargoMetadata
                  [ Package "app" "0.1.0" appPid Nothing Nothing [] Nothing
                  , Package "foo" "1.2.3" fooPid Nothing Nothing [] (Just "git+https://example.com/repo#abc1234")
                  ]
                  [appPid]
                  (Resolve [ResolveNode appPid [NodeDependency fooPid [nullKind]], ResolveNode fooPid []])
          meta `shouldBe'` expected

-- ===========================================================================
-- Name + version + source resolution

twoSourceLock :: Text
twoSourceLock =
  "version = 3\n"
    <> "\n[[package]]\nname = \"app\"\nversion = \"0.1.0\"\ndependencies = [\"foo 1.0.0 ("
    <> registrySource
    <> ")\", \"foo 1.0.0 (git+https://github.com/x/foo#abc123)\"]\n"
    <> "\n[[package]]\nname = \"foo\"\nversion = \"1.0.0\"\nsource = \""
    <> registrySource
    <> "\"\nchecksum = \"aa\"\n"
    <> "\n[[package]]\nname = \"foo\"\nversion = \"1.0.0\"\nsource = \"git+https://github.com/x/foo#abc123\"\n"

ambiguousSourceLock :: Text
ambiguousSourceLock =
  "version = 3\n"
    <> "\n[[package]]\nname = \"app\"\nversion = \"0.1.0\"\ndependencies = [\"foo 1.0.0\"]\n"
    <> "\n[[package]]\nname = \"foo\"\nversion = \"1.0.0\"\nsource = \""
    <> registrySource
    <> "\"\nchecksum = \"aa\"\n"
    <> "\n[[package]]\nname = \"foo\"\nversion = \"1.0.0\"\nsource = \"git+https://github.com/x/foo#abc123\"\n"

pinnedAbsentLock :: Text
pinnedAbsentLock =
  "version = 3\n"
    <> "\n[[package]]\nname = \"app\"\nversion = \"0.1.0\"\ndependencies = [\"ansi_term 0.13.0\"]\n"
    <> "\n[[package]]\nname = \"ansi_term\"\nversion = \"0.12.1\"\nsource = \""
    <> registrySource
    <> "\"\nchecksum = \"bb\"\n"

gitPinMismatchLock :: Text
gitPinMismatchLock =
  "version = 3\n"
    <> "\n[[package]]\nname = \"app\"\nversion = \"0.1.0\"\ndependencies = [\"foo 1.0.0 (git+https://example.com/repo#aaa)\"]\n"
    <> "\n[[package]]\nname = \"foo\"\nversion = \"1.0.0\"\nsource = \"git+https://example.com/repo#bbb\"\n"

gitFragmentlessRefLock :: Text
gitFragmentlessRefLock =
  "version = 3\n"
    <> "\n[[package]]\nname = \"app\"\nversion = \"0.1.0\"\ndependencies = [\"foo 1.0.0 (git+https://example.com/repo)\"]\n"
    <> "\n[[package]]\nname = \"foo\"\nversion = \"1.0.0\"\nsource = \"git+https://example.com/repo#bbb\"\n"

resolutionSpecs :: Spec
resolutionSpecs =
  describe "name + version + source resolution" $ do
    it' "same name+version from two sources resolves each source-suffixed ref distinctly" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/source_suffix")
      members <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root members
      case parseCargoLock twoSourceLock of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          unresolvableDeps lock `shouldBe'` []
          let appPid = PackageId "app" "0.1.0" (sourceUrl "path+file://" root)
              regPid = mkPkgId "foo" "1.0.0"
              gitPid = PackageId "foo" "1.0.0" "git+https://github.com/x/foo"
              meta = lockfileToMetadata lock members analysis
              expected =
                CargoMetadata
                  [ Package "app" "0.1.0" appPid Nothing Nothing [] Nothing
                  , Package "foo" "1.0.0" regPid Nothing Nothing [] (Just registrySource)
                  , Package "foo" "1.0.0" gitPid Nothing Nothing [] (Just "git+https://github.com/x/foo#abc123")
                  ]
                  [appPid]
                  ( Resolve
                      [ ResolveNode appPid [NodeDependency regPid [nullKind], NodeDependency gitPid [nullKind]]
                      , ResolveNode regPid []
                      , ResolveNode gitPid []
                      ]
                  )
          meta `shouldBe'` expected

    it' "an unsourced ref matching two same name+version packages is ambiguous and omitted" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/source_suffix")
      members <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root members
      case parseCargoLock ambiguousSourceLock of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          unresolvableDeps lock `shouldBe'` ["foo"]
          let appPid = PackageId "app" "0.1.0" (sourceUrl "path+file://" root)
              regPid = mkPkgId "foo" "1.0.0"
              gitPid = PackageId "foo" "1.0.0" "git+https://github.com/x/foo"
              meta = lockfileToMetadata lock members analysis
              expected =
                CargoMetadata
                  [ Package "app" "0.1.0" appPid Nothing Nothing [] Nothing
                  , Package "foo" "1.0.0" regPid Nothing Nothing [] (Just registrySource)
                  , Package "foo" "1.0.0" gitPid Nothing Nothing [] (Just "git+https://github.com/x/foo#abc123")
                  ]
                  [appPid]
                  ( Resolve
                      [ ResolveNode appPid []
                      , ResolveNode regPid []
                      , ResolveNode gitPid []
                      ]
                  )
          meta `shouldBe'` expected

    it' "an explicit git pin fragment mismatch is unresolvable and omitted" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/source_suffix")
      members <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root members
      case parseCargoLock gitPinMismatchLock of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          unresolvableDeps lock `shouldBe'` ["foo"]
          let appPid = PackageId "app" "0.1.0" (sourceUrl "path+file://" root)
              fooPid = PackageId "foo" "1.0.0" "git+https://example.com/repo"
              meta = lockfileToMetadata lock members analysis
              expected =
                CargoMetadata
                  [ Package "app" "0.1.0" appPid Nothing Nothing [] Nothing
                  , Package "foo" "1.0.0" fooPid Nothing Nothing [] (Just "git+https://example.com/repo#bbb")
                  ]
                  [appPid]
                  ( Resolve
                      [ ResolveNode appPid []
                      , ResolveNode fooPid []
                      ]
                  )
          meta `shouldBe'` expected

    it' "a fragmentless git ref still matches a fragment-carrying package source" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/source_suffix")
      members <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root members
      case parseCargoLock gitFragmentlessRefLock of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          unresolvableDeps lock `shouldBe'` []
          let appPid = PackageId "app" "0.1.0" (sourceUrl "path+file://" root)
              fooPid = PackageId "foo" "1.0.0" "git+https://example.com/repo"
              meta = lockfileToMetadata lock members analysis
              expected =
                CargoMetadata
                  [ Package "app" "0.1.0" appPid Nothing Nothing [] Nothing
                  , Package "foo" "1.0.0" fooPid Nothing Nothing [] (Just "git+https://example.com/repo#bbb")
                  ]
                  [appPid]
                  ( Resolve
                      [ ResolveNode appPid [NodeDependency fooPid [nullKind]]
                      , ResolveNode fooPid []
                      ]
                  )
          meta `shouldBe'` expected

    it' "a pinned version absent from the lock is unresolvable and omitted" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/missing_pinned")
      members <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root members
      case parseCargoLock pinnedAbsentLock of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          members `shouldBe'` [WorkspaceMember "app" root]
          unresolvableDeps lock `shouldBe'` ["ansi_term"]
          let appPid = PackageId "app" "0.1.0" (sourceUrl "path+file://" root)
              atPid = mkPkgId "ansi_term" "0.12.1"
              meta = lockfileToMetadata lock members analysis
              expected =
                CargoMetadata
                  [ Package "app" "0.1.0" appPid Nothing Nothing [] Nothing
                  , Package "ansi_term" "0.12.1" atPid Nothing Nothing [] (Just registrySource)
                  ]
                  [appPid]
                  ( Resolve
                      [ ResolveNode appPid []
                      , ResolveNode atPid []
                      ]
                  )
          meta `shouldBe'` expected

-- ===========================================================================
-- Golden lockfile -> CargoMetadata conversions

goldenWsLock :: Text
goldenWsLock =
  "version = 3\n"
    <> "\n[[package]]\nname = \"app\"\nversion = \"0.1.0\"\ndependencies = [\"mylib\", \"dual 1.0.0\", \"serde 1.0.100\"]\n"
    <> "\n[[package]]\nname = \"mylib\"\nversion = \"0.1.0\"\ndependencies = [\"serde 1.0.100\"]\n"
    <> "\n[[package]]\nname = \"dual\"\nversion = \"1.0.0\"\nsource = \"registry+https://github.com/rust-lang/crates.io-index\"\nchecksum = \"dd\"\n"
    <> "\n[[package]]\nname = \"serde\"\nversion = \"1.0.100\"\nsource = \"registry+https://github.com/rust-lang/crates.io-index\"\nchecksum = \"abcd\"\n"

rootpkgWsLock :: Text
rootpkgWsLock =
  "version = 3\n"
    <> "\n[[package]]\nname = \"alpha\"\nversion = \"0.1.0\"\ndependencies = [\"shared_reg 1.0.0\"]\n"
    <> "\n[[package]]\nname = \"buildd\"\nversion = \"1.0.0\"\nsource = \"registry+https://github.com/rust-lang/crates.io-index\"\nchecksum = \"bb\"\n"
    <> "\n[[package]]\nname = \"devdep\"\nversion = \"1.0.0\"\nsource = \"registry+https://github.com/rust-lang/crates.io-index\"\nchecksum = \"dd\"\n"
    <> "\n[[package]]\nname = \"rootpkg\"\nversion = \"0.1.0\"\ndependencies = [\"alpha\", \"buildd 1.0.0\", \"devdep 1.0.0\", \"shared_reg 1.0.0\"]\n"
    <> "\n[[package]]\nname = \"shared_reg\"\nversion = \"1.0.0\"\nsource = \"registry+https://github.com/rust-lang/crates.io-index\"\nchecksum = \"ss\"\n"

gitWsLock :: Text
gitWsLock =
  "version = 3\n"
    <> "\n[[package]]\nname = \"app\"\nversion = \"0.1.0\"\ndependencies = [\"tagged\", \"untagged\"]\n"
    <> "\n[[package]]\nname = \"tagged\"\nversion = \"1.2.3\"\nsource = \"git+https://github.com/x/tagged?tag=v1.2.3#feedface\"\n"
    <> "\n[[package]]\nname = \"untagged\"\nversion = \"0.5.0\"\nsource = \"git+https://github.com/x/untagged?rev=deadbeef#0abc123def456\"\n"

nonmemberWsLock :: Text
nonmemberWsLock =
  "version = 3\n"
    <> "\n[[package]]\nname = \"app\"\nversion = \"0.1.0\"\ndependencies = [\"ext\"]\n"
    <> "\n[[package]]\nname = \"ext\"\nversion = \"1.0.0\"\nsource = \"git+https://github.com/x/ext?tag=v1.0#abc123\"\ndependencies = [\"ext_build 0.2.0\"]\n"
    <> "\n[[package]]\nname = \"ext_build\"\nversion = \"0.2.0\"\nsource = \"registry+https://github.com/rust-lang/crates.io-index\"\nchecksum = \"zz\"\n"

disambigLock :: Text
disambigLock =
  "version = 3\n"
    <> "\n[[package]]\nname = \"disambig\"\nversion = \"0.1.0\"\ndependencies = [\"ansi_term 0.12.1\", \"ansi_term 0.11.0\"]\n"
    <> "\n[[package]]\nname = \"ansi_term\"\nversion = \"0.11.0\"\nsource = \"registry+https://github.com/rust-lang/crates.io-index\"\nchecksum = \"aa\"\n"
    <> "\n[[package]]\nname = \"ansi_term\"\nversion = \"0.12.1\"\nsource = \"registry+https://github.com/rust-lang/crates.io-index\"\nchecksum = \"bb\"\n"

compatUnifyLock :: Text
compatUnifyLock =
  "version = 3\n"
    <> "\n[[package]]\nname = \"compat_unify\"\nversion = \"0.1.0\"\ndependencies = [\"ansi_term 0.12.1\"]\n"
    <> "\n[[package]]\nname = \"ansi_term\"\nversion = \"0.12.1\"\nsource = \"registry+https://github.com/rust-lang/crates.io-index\"\nchecksum = \"cc\"\n"

-- | A v1 lockfile: no top-level "version" key, checksums in [metadata].
legacyV1ConversionLock :: Text
legacyV1ConversionLock =
  "[[package]]\n"
    <> "name = \"legacy_app\"\n"
    <> "version = \"0.1.0\"\n"
    <> "dependencies = [\n"
    <> " \"bar 0.1.0 (registry+https://github.com/rust-lang/crates.io-index)\",\n"
    <> "]\n"
    <> "\n[[package]]\n"
    <> "name = \"bar\"\n"
    <> "version = \"0.1.0\"\n"
    <> "source = \"registry+https://github.com/rust-lang/crates.io-index\"\n"
    <> "\n[metadata]\n"
    <> "\"checksum bar 0.1.0 (registry+https://github.com/rust-lang/crates.io-index)\" = \"b1f5388f38ba8b63a4c1c94a0f11945f67330b630664e38827200af0852c104a\"\n"

driftedLock :: Text
driftedLock =
  "version = 3\n"
    <> "\n[[package]]\nname = \"drifted\"\nversion = \"0.1.0\"\ndependencies = [\"ansi_term 0.13.0\"]\n"
    <> "\n[[package]]\nname = \"ansi_term\"\nversion = \"0.13.0\"\nsource = \"registry+https://github.com/rust-lang/crates.io-index\"\nchecksum = \"dd\"\n"

versionlessLock :: Text
versionlessLock =
  "version = 3\n"
    <> "\n[[package]]\nname = \"versionless\"\nversion = \"0.1.0\"\ndependencies = [\"shared 0.1.0\", \"shared 1.2.0\"]\n"
    <> "\n[[package]]\nname = \"shared\"\nversion = \"0.1.0\"\n"
    <> "\n[[package]]\nname = \"shared\"\nversion = \"1.2.0\"\nsource = \"registry+https://github.com/rust-lang/crates.io-index\"\nchecksum = \"ee\"\n"

prereleaseWsLock :: Text
prereleaseWsLock =
  "version = 3\n"
    <> "\n[[package]]\nname = \"app\"\nversion = \"0.1.0\"\ndependencies = [\"foo 1.2.3-beta\"]\n"
    <> "\n[[package]]\nname = \"foo\"\nversion = \"1.2.3-beta\"\nsource = \"registry+https://github.com/rust-lang/crates.io-index\"\nchecksum = \"ff\"\n"

goldenConversionSpecs :: Spec
goldenConversionSpecs =
  describe "lockfile -> CargoMetadata conversion" $ do
    -- 'buildGraph' applies 'shrinkRoots', which drops the member roots, so
    -- the graph assertions below check only the surviving non-member
    -- dependencies; the member PackageIds/edges are pinned by the structural
    -- 'CargoMetadata' equality asserted above each graph check.
    it' "2-member workspace: prod+build registry dep gets both environments" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/golden_ws")
      members <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root members
      case parseCargoLock goldenWsLock of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          let appDir = root </> $(mkRelDir "crates/app")
              libDir = root </> $(mkRelDir "crates/lib")
              appPid = PackageId "app" "0.1.0" (sourceUrl "path+file://" appDir)
              libPid = PackageId "mylib" "0.1.0" (sourceUrl "path+file://" libDir)
          members `shouldBe'` [WorkspaceMember "app" appDir, WorkspaceMember "mylib" libDir]
          let dualPid = mkPkgId "dual" "1.0.0"
              serdePid = mkPkgId "serde" "1.0.100"
              meta = lockfileToMetadata lock members analysis
              expected =
                CargoMetadata
                  [ Package "app" "0.1.0" appPid Nothing Nothing [] Nothing
                  , Package "mylib" "0.1.0" libPid Nothing Nothing [] Nothing
                  , Package "dual" "1.0.0" dualPid Nothing Nothing [] (Just registrySource)
                  , Package "serde" "1.0.100" serdePid Nothing Nothing [] (Just registrySource)
                  ]
                  [appPid, libPid]
                  ( Resolve
                      [ ResolveNode appPid [NodeDependency libPid [nullKind], NodeDependency dualPid [nullKind, devKind "build"], NodeDependency serdePid [nullKind]]
                      , ResolveNode libPid [NodeDependency serdePid [nullKind]]
                      , ResolveNode dualPid []
                      , ResolveNode serdePid []
                      ]
                  )
          meta `shouldBe'` expected

          let graph = buildGraph False meta
              dualDep = mkDep "dual" "1.0.0" CargoType [EnvProduction, EnvDevelopment]
              serdeDep = mkDep "serde" "1.0.100" CargoType [EnvProduction]
          expectDeps' [dualDep, serdeDep] graph
          expectDirect' [dualDep, serdeDep] graph

    it' "a prerelease normal dep is not unioned with a non-matching build dep" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/prerelease_ws")
      members <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root members
      case parseCargoLock prereleaseWsLock of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          members `shouldBe'` [WorkspaceMember "app" root]
          let appPid = PackageId "app" "0.1.0" (sourceUrl "path+file://" root)
              fooPid = mkPkgId "foo" "1.2.3-beta"
              meta = lockfileToMetadata lock members analysis
          meta
            `shouldBe'` CargoMetadata
              [ Package "app" "0.1.0" appPid Nothing Nothing [] Nothing
              , Package "foo" "1.2.3-beta" fooPid Nothing Nothing [] (Just registrySource)
              ]
              [appPid]
              (Resolve [ResolveNode appPid [NodeDependency fooPid [nullKind]], ResolveNode fooPid []])
          let graph = buildGraph False meta
              fooDep = mkDep "foo" "1.2.3-beta" CargoType [EnvProduction]
          expectDeps' [fooDep] graph
          expectDirect' [fooDep] graph

    it' "a non-virtual workspace's root package is a member with its own dep kinds" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/rootpkg_ws")
      members <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root members
      case parseCargoLock rootpkgWsLock of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          let alphaDir = root </> $(mkRelDir "crates/alpha")
              rootPid = PackageId "rootpkg" "0.1.0" (sourceUrl "path+file://" root)
              alphaPid = PackageId "alpha" "0.1.0" (sourceUrl "path+file://" alphaDir)
          members `shouldBe'` [WorkspaceMember "rootpkg" root, WorkspaceMember "alpha" alphaDir]
          let builddPid = mkPkgId "buildd" "1.0.0"
              devdepPid = mkPkgId "devdep" "1.0.0"
              sharedPid = mkPkgId "shared_reg" "1.0.0"
              meta = lockfileToMetadata lock members analysis
          map pkgIdName (metadataWorkspaceMembers meta) `shouldBe'` ["alpha", "rootpkg"]
          let expected =
                CargoMetadata
                  [ Package "alpha" "0.1.0" alphaPid Nothing Nothing [] Nothing
                  , Package "buildd" "1.0.0" builddPid Nothing Nothing [] (Just registrySource)
                  , Package "devdep" "1.0.0" devdepPid Nothing Nothing [] (Just registrySource)
                  , Package "rootpkg" "0.1.0" rootPid Nothing Nothing [] Nothing
                  , Package "shared_reg" "1.0.0" sharedPid Nothing Nothing [] (Just registrySource)
                  ]
                  [alphaPid, rootPid]
                  ( Resolve
                      [ ResolveNode alphaPid [NodeDependency sharedPid [nullKind]]
                      , ResolveNode builddPid []
                      , ResolveNode devdepPid []
                      , ResolveNode rootPid [NodeDependency alphaPid [nullKind], NodeDependency builddPid [devKind "build"], NodeDependency devdepPid [devKind "dev"], NodeDependency sharedPid [nullKind]]
                      , ResolveNode sharedPid []
                      ]
                  )
          meta `shouldBe'` expected

          let graph = buildGraph False meta
              builddDep = mkDep "buildd" "1.0.0" CargoType [EnvDevelopment]
              devdepDep = mkDep "devdep" "1.0.0" CargoType [EnvDevelopment]
              sharedDep = mkDep "shared_reg" "1.0.0" CargoType [EnvProduction]
          expectDeps' [builddDep, devdepDep, sharedDep] graph
          expectDirect' [builddDep, devdepDep, sharedDep] graph
          map dependencyName (Graphing.directList graph) `shouldNotContain'` ["rootpkg"]

    it' "git deps: tagged keeps the crate version, untagged uses the commit hash" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/git_ws")
      members <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root members
      case parseCargoLock gitWsLock of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          let appDir = root </> $(mkRelDir "crates/app")
              appPid = PackageId "app" "0.1.0" (sourceUrl "path+file://" appDir)
          members `shouldBe'` [WorkspaceMember "app" appDir]
          let taggedPid = PackageId "tagged" "1.2.3" "git+https://github.com/x/tagged?tag=v1.2.3"
              untaggedPid = PackageId "untagged" "0.5.0" "git+https://github.com/x/untagged?rev=deadbeef"
              meta = lockfileToMetadata lock members analysis
              expected =
                CargoMetadata
                  [ Package "app" "0.1.0" appPid Nothing Nothing [] Nothing
                  , Package "tagged" "1.2.3" taggedPid Nothing Nothing [] (Just "git+https://github.com/x/tagged?tag=v1.2.3#feedface")
                  , Package "untagged" "0.5.0" untaggedPid Nothing Nothing [] (Just "git+https://github.com/x/untagged?rev=deadbeef#0abc123def456")
                  ]
                  [appPid]
                  ( Resolve
                      [ ResolveNode appPid [NodeDependency taggedPid [nullKind], NodeDependency untaggedPid [nullKind]]
                      , ResolveNode taggedPid []
                      , ResolveNode untaggedPid []
                      ]
                  )
          meta `shouldBe'` expected

          -- The commit-hash version for an untagged git dep (and git-backed
          -- locator names) only surface when 'emitGitBackedLocators' is True,
          -- so this test drives 'buildGraph' with True.
          let graph = buildGraph True meta
              taggedDep = mkDep "github.com/x/tagged#tagged" "1.2.3" CargoType [EnvProduction]
              untaggedDep = mkDep "github.com/x/untagged#untagged" "0abc123def456" CargoType [EnvProduction]
          expectDeps' [taggedDep, untaggedDep] graph
          expectDirect' [taggedDep, untaggedDep] graph

    it' "non-member package build-dep subtree is labeled Production (accepted gap)" $ do
      -- "ext_build" is reachable from the member "app" under a prod dep, so
      -- its propagated set is {prod} and the non-member edge into it inherits
      -- that set (the accepted gap, see the "Strategy.Cargo.Lock" header).
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/nonmember_ws")
      members <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root members
      case parseCargoLock nonmemberWsLock of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          let appDir = root </> $(mkRelDir "crates/app")
              appPid = PackageId "app" "0.1.0" (sourceUrl "path+file://" appDir)
          members `shouldBe'` [WorkspaceMember "app" appDir]
          let extPid = PackageId "ext" "1.0.0" "git+https://github.com/x/ext?tag=v1.0"
              extBuildPid = mkPkgId "ext_build" "0.2.0"
              meta = lockfileToMetadata lock members analysis
              expected =
                CargoMetadata
                  [ Package "app" "0.1.0" appPid Nothing Nothing [] Nothing
                  , Package "ext" "1.0.0" extPid Nothing Nothing [] (Just "git+https://github.com/x/ext?tag=v1.0#abc123")
                  , Package "ext_build" "0.2.0" extBuildPid Nothing Nothing [] (Just registrySource)
                  ]
                  [appPid]
                  ( Resolve
                      [ ResolveNode appPid [NodeDependency extPid [nullKind]]
                      , ResolveNode extPid [NodeDependency extBuildPid [nullKind]]
                      , ResolveNode extBuildPid []
                      ]
                  )
          meta `shouldBe'` expected

          let graph = buildGraph False meta
              extDep = mkDep "ext" "1.0.0" CargoType [EnvProduction]
              extBuildDep = mkDep "ext_build" "0.2.0" CargoType [EnvProduction]
          expectDeps' [extDep, extBuildDep] graph
          expectDirect' [extDep] graph

    it' "name-version disambiguation: two ansi_term versions stay distinct" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/disambig")
      members <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root members
      case parseCargoLock disambigLock of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          members `shouldBe'` [WorkspaceMember "disambig" root]
          let dPid = PackageId "disambig" "0.1.0" (sourceUrl "path+file://" root)
              at11 = mkPkgId "ansi_term" "0.11.0"
              at12 = mkPkgId "ansi_term" "0.12.1"
              meta = lockfileToMetadata lock members analysis
              expected =
                CargoMetadata
                  [ Package "disambig" "0.1.0" dPid Nothing Nothing [] Nothing
                  , Package "ansi_term" "0.11.0" at11 Nothing Nothing [] (Just registrySource)
                  , Package "ansi_term" "0.12.1" at12 Nothing Nothing [] (Just registrySource)
                  ]
                  [dPid]
                  ( Resolve
                      [ ResolveNode dPid [NodeDependency at12 [nullKind], NodeDependency at11 [devKind "build"]]
                      , ResolveNode at11 []
                      , ResolveNode at12 []
                      ]
                  )
          meta `shouldBe'` expected

          let graph = buildGraph False meta
              at11Dep = mkDep "ansi_term" "0.11.0" CargoType [EnvDevelopment]
              at12Dep = mkDep "ansi_term" "0.12.1" CargoType [EnvProduction]
          expectDeps' [at11Dep, at12Dep] graph
          expectDirect' [at11Dep, at12Dep] graph

    it' "a dep declared with a compatible version req in two sections keeps both kinds" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/compat_unify")
      members <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root members
      case parseCargoLock compatUnifyLock of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          members `shouldBe'` [WorkspaceMember "compat_unify" root]
          let cuPid = PackageId "compat_unify" "0.1.0" (sourceUrl "path+file://" root)
              at12 = mkPkgId "ansi_term" "0.12.1"
              meta = lockfileToMetadata lock members analysis
              expected =
                CargoMetadata
                  [ Package "compat_unify" "0.1.0" cuPid Nothing Nothing [] Nothing
                  , Package "ansi_term" "0.12.1" at12 Nothing Nothing [] (Just registrySource)
                  ]
                  [cuPid]
                  ( Resolve
                      [ ResolveNode cuPid [NodeDependency at12 [nullKind, devKind "build"]]
                      , ResolveNode at12 []
                      ]
                  )
          meta `shouldBe'` expected

          let graph = buildGraph False meta
              at12Dep = mkDep "ansi_term" "0.12.1" CargoType [EnvProduction, EnvDevelopment]
          expectDeps' [at12Dep] graph
          expectDirect' [at12Dep] graph

    it' "a lockfile that drifted past every declared req falls back to the union of kinds" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/drifted")
      members <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root members
      case parseCargoLock driftedLock of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          members `shouldBe'` [WorkspaceMember "drifted" root]
          let dPid = PackageId "drifted" "0.1.0" (sourceUrl "path+file://" root)
              at13 = mkPkgId "ansi_term" "0.13.0"
              meta = lockfileToMetadata lock members analysis
              expected =
                CargoMetadata
                  [ Package "drifted" "0.1.0" dPid Nothing Nothing [] Nothing
                  , Package "ansi_term" "0.13.0" at13 Nothing Nothing [] (Just registrySource)
                  ]
                  [dPid]
                  ( Resolve
                      [ ResolveNode dPid [NodeDependency at13 [nullKind, devKind "build"]]
                      , ResolveNode at13 []
                      ]
                  )
          meta `shouldBe'` expected

          let graph = buildGraph False meta
              at13Dep = mkDep "ansi_term" "0.13.0" CargoType [EnvProduction, EnvDevelopment]
          expectDeps' [at13Dep] graph
          expectDirect' [at13Dep] graph

    it' "a versionless (path) declaration and a versioned registry req keep per-source kinds" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/versionless")
      members <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root members
      case parseCargoLock versionlessLock of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          members `shouldBe'` [WorkspaceMember "versionless" root]
          let vPid = PackageId "versionless" "0.1.0" (sourceUrl "path+file://" root)
              sharedDir = root </> $(mkRelDir "libs/shared")
              sharedPathPid = PackageId "shared" "0.1.0" (sourceUrl "file://" sharedDir)
              sharedRegPid = mkPkgId "shared" "1.2.0"
              meta = lockfileToMetadata lock members analysis
              expected =
                CargoMetadata
                  [ Package "versionless" "0.1.0" vPid Nothing Nothing [] Nothing
                  , Package "shared" "0.1.0" sharedPathPid Nothing Nothing [] Nothing
                  , Package "shared" "1.2.0" sharedRegPid Nothing Nothing [] (Just registrySource)
                  ]
                  [vPid]
                  ( Resolve
                      [ ResolveNode vPid [NodeDependency sharedPathPid [nullKind], NodeDependency sharedRegPid [devKind "build"]]
                      , ResolveNode sharedPathPid []
                      , ResolveNode sharedRegPid []
                      ]
                  )
          meta `shouldBe'` expected

    it' "a legacy v1 lockfile converts end to end (full dep strings resolve)" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/legacy_v1_ws")
      members <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root members
      case parseCargoLock legacyV1ConversionLock of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          lockVersion lock `shouldBe'` 1
          lockWarnings lock `shouldBe'` []
          members `shouldBe'` [WorkspaceMember "legacy_app" root]
          let appPid = PackageId "legacy_app" "0.1.0" (sourceUrl "path+file://" root)
              barPid = mkPkgId "bar" "0.1.0"
              meta = lockfileToMetadata lock members analysis
              expected =
                CargoMetadata
                  [ Package "legacy_app" "0.1.0" appPid Nothing Nothing [] Nothing
                  , Package "bar" "0.1.0" barPid Nothing Nothing [] (Just registrySource)
                  ]
                  [appPid]
                  ( Resolve
                      [ ResolveNode appPid [NodeDependency barPid [nullKind]]
                      , ResolveNode barPid []
                      ]
                  )
          meta `shouldBe'` expected

          let graph = buildGraph False meta
              barDep = mkDep "bar" "0.1.0" CargoType [EnvProduction]
          expectDeps' [barDep] graph
          expectDirect' [barDep] graph

-- ===========================================================================
-- Propagation of dependency kinds through the lockfile graph

chainLock :: Text
chainLock =
  "version = 3\n"
    <> "\n[[package]]\nname = \"a\"\nversion = \"1.0.0\"\nsource = \"registry+https://github.com/rust-lang/crates.io-index\"\nchecksum = \"aa\"\ndependencies = [\"b 1.0.0\"]\n"
    <> "\n[[package]]\nname = \"app\"\nversion = \"0.1.0\"\ndependencies = [\"a 1.0.0\"]\n"
    <> "\n[[package]]\nname = \"b\"\nversion = \"1.0.0\"\nsource = \"registry+https://github.com/rust-lang/crates.io-index\"\nchecksum = \"bb\"\n"

cyclicLock :: Text
cyclicLock =
  "version = 3\n"
    <> "\n[[package]]\nname = \"a\"\nversion = \"1.0.0\"\nsource = \"registry+https://github.com/rust-lang/crates.io-index\"\nchecksum = \"aa\"\ndependencies = [\"b 1.0.0\"]\n"
    <> "\n[[package]]\nname = \"app\"\nversion = \"0.1.0\"\ndependencies = [\"a 1.0.0\"]\n"
    <> "\n[[package]]\nname = \"b\"\nversion = \"1.0.0\"\nsource = \"registry+https://github.com/rust-lang/crates.io-index\"\nchecksum = \"bb\"\ndependencies = [\"a 1.0.0\"]\n"

mixedReachLock :: Text
mixedReachLock =
  "version = 3\n"
    <> "\n[[package]]\nname = \"a\"\nversion = \"1.0.0\"\nsource = \"registry+https://github.com/rust-lang/crates.io-index\"\nchecksum = \"aa\"\ndependencies = [\"b 1.0.0\"]\n"
    <> "\n[[package]]\nname = \"app\"\nversion = \"0.1.0\"\ndependencies = [\"a 1.0.0\", \"c 1.0.0\"]\n"
    <> "\n[[package]]\nname = \"b\"\nversion = \"1.0.0\"\nsource = \"registry+https://github.com/rust-lang/crates.io-index\"\nchecksum = \"bb\"\n"
    <> "\n[[package]]\nname = \"c\"\nversion = \"1.0.0\"\nsource = \"registry+https://github.com/rust-lang/crates.io-index\"\nchecksum = \"cc\"\ndependencies = [\"b 1.0.0\"]\n"

orphanLock :: Text
orphanLock =
  "version = 3\n"
    <> "\n[[package]]\nname = \"app\"\nversion = \"0.1.0\"\n"
    <> "\n[[package]]\nname = \"orphan\"\nversion = \"1.0.0\"\nsource = \"registry+https://github.com/rust-lang/crates.io-index\"\nchecksum = \"oo\"\ndependencies = [\"orphan_child 2.0.0\"]\n"
    <> "\n[[package]]\nname = \"orphan_child\"\nversion = \"2.0.0\"\nsource = \"registry+https://github.com/rust-lang/crates.io-index\"\nchecksum = \"cc\"\n"

propagationSpecs :: Spec
propagationSpecs =
  describe "lockfile dependency-kind propagation" $ do
    it' "a dev-only transitive chain labels the whole subtree dev" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/dev_chain_ws")
      members <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root members
      case parseCargoLock chainLock of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          let appDir = root </> $(mkRelDir "crates/app")
              appPid = PackageId "app" "0.1.0" (sourceUrl "path+file://" appDir)
          members `shouldBe'` [WorkspaceMember "app" appDir]
          let aPid = mkPkgId "a" "1.0.0"
              bPid = mkPkgId "b" "1.0.0"
              meta = lockfileToMetadata lock members analysis
              expected =
                CargoMetadata
                  [ Package "a" "1.0.0" aPid Nothing Nothing [] (Just registrySource)
                  , Package "app" "0.1.0" appPid Nothing Nothing [] Nothing
                  , Package "b" "1.0.0" bPid Nothing Nothing [] (Just registrySource)
                  ]
                  [appPid]
                  ( Resolve
                      [ ResolveNode aPid [NodeDependency bPid [devKind "dev"]]
                      , ResolveNode appPid [NodeDependency aPid [devKind "dev"]]
                      , ResolveNode bPid []
                      ]
                  )
          meta `shouldBe'` expected

          let graph = buildGraph False meta
              aDep = mkDep "a" "1.0.0" CargoType [EnvDevelopment]
              bDep = mkDep "b" "1.0.0" CargoType [EnvDevelopment]
          expectDeps' [aDep, bDep] graph
          expectDirect' [aDep] graph

    it' "a package reachable via both prod and dev edges carries both kinds" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/mixed_reach_ws")
      members <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root members
      case parseCargoLock mixedReachLock of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          let appDir = root </> $(mkRelDir "crates/app")
              appPid = PackageId "app" "0.1.0" (sourceUrl "path+file://" appDir)
          members `shouldBe'` [WorkspaceMember "app" appDir]
          let aPid = mkPkgId "a" "1.0.0"
              bPid = mkPkgId "b" "1.0.0"
              cPid = mkPkgId "c" "1.0.0"
              meta = lockfileToMetadata lock members analysis
              expected =
                CargoMetadata
                  [ Package "a" "1.0.0" aPid Nothing Nothing [] (Just registrySource)
                  , Package "app" "0.1.0" appPid Nothing Nothing [] Nothing
                  , Package "b" "1.0.0" bPid Nothing Nothing [] (Just registrySource)
                  , Package "c" "1.0.0" cPid Nothing Nothing [] (Just registrySource)
                  ]
                  [appPid]
                  ( Resolve
                      [ ResolveNode aPid [NodeDependency bPid [nullKind, devKind "dev"]]
                      , ResolveNode appPid [NodeDependency aPid [nullKind], NodeDependency cPid [devKind "dev"]]
                      , ResolveNode bPid []
                      , ResolveNode cPid [NodeDependency bPid [nullKind, devKind "dev"]]
                      ]
                  )
          meta `shouldBe'` expected

          let graph = buildGraph False meta
              aDep = mkDep "a" "1.0.0" CargoType [EnvProduction]
              bDep = mkDep "b" "1.0.0" CargoType [EnvProduction, EnvDevelopment]
              cDep = mkDep "c" "1.0.0" CargoType [EnvDevelopment]
          expectDeps' [aDep, bDep, cDep] graph
          expectDirect' [aDep, cDep] graph

    it' "a dev-dependency cycle between non-member packages terminates and labels both dev" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/cyclic_ws")
      members <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root members
      case parseCargoLock cyclicLock of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          let appDir = root </> $(mkRelDir "crates/app")
              appPid = PackageId "app" "0.1.0" (sourceUrl "path+file://" appDir)
          members `shouldBe'` [WorkspaceMember "app" appDir]
          let aPid = mkPkgId "a" "1.0.0"
              bPid = mkPkgId "b" "1.0.0"
              meta = lockfileToMetadata lock members analysis
              expected =
                CargoMetadata
                  [ Package "a" "1.0.0" aPid Nothing Nothing [] (Just registrySource)
                  , Package "app" "0.1.0" appPid Nothing Nothing [] Nothing
                  , Package "b" "1.0.0" bPid Nothing Nothing [] (Just registrySource)
                  ]
                  [appPid]
                  ( Resolve
                      [ ResolveNode aPid [NodeDependency bPid [devKind "dev"]]
                      , ResolveNode appPid [NodeDependency aPid [devKind "dev"]]
                      , ResolveNode bPid [NodeDependency aPid [devKind "dev"]]
                      ]
                  )
          meta `shouldBe'` expected

          let graph = buildGraph False meta
              aDep = mkDep "a" "1.0.0" CargoType [EnvDevelopment]
              bDep = mkDep "b" "1.0.0" CargoType [EnvDevelopment]
          expectDeps' [aDep, bDep] graph
          expectDirect' [aDep] graph

    it' "a build-only transitive chain labels the whole subtree build" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/build_chain_ws")
      members <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root members
      case parseCargoLock chainLock of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          let appDir = root </> $(mkRelDir "crates/app")
              appPid = PackageId "app" "0.1.0" (sourceUrl "path+file://" appDir)
          members `shouldBe'` [WorkspaceMember "app" appDir]
          let aPid = mkPkgId "a" "1.0.0"
              bPid = mkPkgId "b" "1.0.0"
              meta = lockfileToMetadata lock members analysis
              expected =
                CargoMetadata
                  [ Package "a" "1.0.0" aPid Nothing Nothing [] (Just registrySource)
                  , Package "app" "0.1.0" appPid Nothing Nothing [] Nothing
                  , Package "b" "1.0.0" bPid Nothing Nothing [] (Just registrySource)
                  ]
                  [appPid]
                  ( Resolve
                      [ ResolveNode aPid [NodeDependency bPid [devKind "build"]]
                      , ResolveNode appPid [NodeDependency aPid [devKind "build"]]
                      , ResolveNode bPid []
                      ]
                  )
          meta `shouldBe'` expected

          let graph = buildGraph False meta
              aDep = mkDep "a" "1.0.0" CargoType [EnvDevelopment]
              bDep = mkDep "b" "1.0.0" CargoType [EnvDevelopment]
          expectDeps' [aDep, bDep] graph
          expectDirect' [aDep] graph

    it' "an orphan package unreachable from any member defaults to production" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/orphan_ws")
      members <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root members
      case parseCargoLock orphanLock of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          let appDir = root </> $(mkRelDir "crates/app")
              appPid = PackageId "app" "0.1.0" (sourceUrl "path+file://" appDir)
          members `shouldBe'` [WorkspaceMember "app" appDir]
          let orphanPid = mkPkgId "orphan" "1.0.0"
              childPid = mkPkgId "orphan_child" "2.0.0"
              meta = lockfileToMetadata lock members analysis
              expected =
                CargoMetadata
                  [ Package "app" "0.1.0" appPid Nothing Nothing [] Nothing
                  , Package "orphan" "1.0.0" orphanPid Nothing Nothing [] (Just registrySource)
                  , Package "orphan_child" "2.0.0" childPid Nothing Nothing [] (Just registrySource)
                  ]
                  [appPid]
                  ( Resolve
                      [ ResolveNode appPid []
                      , ResolveNode orphanPid [NodeDependency childPid [nullKind]]
                      , ResolveNode childPid []
                      ]
                  )
          meta `shouldBe'` expected

          let graph = buildGraph False meta
              orphanDep = mkDep "orphan" "1.0.0" CargoType [EnvProduction]
              childDep = mkDep "orphan_child" "2.0.0" CargoType [EnvProduction]
          expectDeps' [orphanDep, childDep] graph
          expectEdge' graph orphanDep childDep
          expectDirect' [] graph

-- ===========================================================================
-- Remaining lockfile edge cases

writeTomlAt :: Path Abs Dir -> Text -> EffectStack ()
writeTomlAt dir contents = do
  sendIO $ createDirectoryIfMissing True (toFilePath dir)
  sendIO $ writeFile (toFilePath (dir </> $(mkRelFile "Cargo.toml"))) (toString contents)

nestedPathLock :: Text
nestedPathLock =
  "version = 3\n"
    <> "\n[[package]]\nname = \"app\"\nversion = \"0.1.0\"\ndependencies = [\"pathdep\"]\n"
    <> "\n[[package]]\nname = \"pathdep\"\nversion = \"0.1.0\"\ndependencies = [\"nested\"]\n"
    <> "\n[[package]]\nname = \"nested\"\nversion = \"0.1.0\"\n"

versionlessGitLock :: Text
versionlessGitLock =
  "version = 3\n"
    <> "\n[[package]]\nname = \"app\"\nversion = \"0.1.0\"\ndependencies = [\"git_dep_b\", \"git_dep_tagged\"]\n"
    <> "\n[[package]]\nname = \"git_dep_b\"\nsource = \"git+https://github.com/example/git_dep_b#def456abc7890123456789012345678901234abcd\"\n"
    <> "\n[[package]]\nname = \"git_dep_tagged\"\nsource = \"git+https://github.com/example/git_dep_tagged?tag=v1.0.0#abc123\"\n"

lockfileEdgeCaseSpecs :: Spec
lockfileEdgeCaseSpecs =
  describe "lockfile edge cases" $ do
    it' "a transitive nested path dep resolves to its real file:// directory" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/nested_path_ws")
      members <- enumerateWorkspaceMembers root
      members `shouldBe'` [WorkspaceMember "app" root]
      analysis <- analyzeManifests root members
      let pathdepDir = root </> $(mkRelDir "libs/pathdep")
          nestedDir = root </> $(mkRelDir "libs/nested")
      localPathDir analysis "pathdep" `shouldBe'` Just pathdepDir
      localPathDir analysis "nested" `shouldBe'` Just nestedDir
      case parseCargoLock nestedPathLock of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          unresolvableDeps lock `shouldBe'` []
          let appPid = PackageId "app" "0.1.0" (sourceUrl "path+file://" root)
              pathdepPid = PackageId "pathdep" "0.1.0" (sourceUrl "file://" pathdepDir)
              nestedPid = PackageId "nested" "0.1.0" (sourceUrl "file://" nestedDir)
              meta = lockfileToMetadata lock members analysis
              expected =
                CargoMetadata
                  [ Package "app" "0.1.0" appPid Nothing Nothing [] Nothing
                  , Package "pathdep" "0.1.0" pathdepPid Nothing Nothing [] Nothing
                  , Package "nested" "0.1.0" nestedPid Nothing Nothing [] Nothing
                  ]
                  [appPid]
                  ( Resolve
                      [ ResolveNode appPid [NodeDependency pathdepPid [nullKind]]
                      , ResolveNode pathdepPid [NodeDependency nestedPid [nullKind]]
                      , ResolveNode nestedPid []
                      ]
                  )
          meta `shouldBe'` expected
          let graph = buildGraph False meta
              pathdepDep = mkDep (fileUrlPath pathdepDir) "0.1.0" UnresolvedPathType [EnvProduction]
              nestedDep = mkDep (fileUrlPath nestedDir) "0.1.0" UnresolvedPathType [EnvProduction]
          expectDeps' [pathdepDep, nestedDep] graph
          expectDirect' [pathdepDep] graph
          expectEdge' graph pathdepDep nestedDep

    itWithTempDir' "an implicit in-workspace path dependency becomes a member" $ \dir -> do
      writeTomlAt dir "[workspace]\nmembers = [\"crates/app\"]\n"
      writeTomlAt (dir </> $(mkRelDir "crates/app")) "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\nhelper = { path = \"../../libs/helper\" }\n"
      writeTomlAt (dir </> $(mkRelDir "libs/helper")) "[package]\nname = \"helper\"\nversion = \"0.1.0\"\n"
      ms <- enumerateWorkspaceMembers dir
      let appDir = dir </> $(mkRelDir "crates/app")
          helperDir = dir </> $(mkRelDir "libs/helper")
      ms `shouldBe'` [WorkspaceMember "app" appDir, WorkspaceMember "helper" helperDir]

    itWithTempDir' "a workspace exclude keeps an implicit path dependency out of the members" $ \dir -> do
      writeTomlAt dir "[workspace]\nmembers = [\"app\"]\nexclude = [\"libs/helper\"]\n"
      writeTomlAt (dir </> $(mkRelDir "app")) "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\nhelper = { path = \"../libs/helper\" }\n"
      writeTomlAt (dir </> $(mkRelDir "libs/helper")) "[package]\nname = \"helper\"\nversion = \"0.1.0\"\n"
      ms <- enumerateWorkspaceMembers dir
      ms `shouldBe'` [WorkspaceMember "app" (dir </> $(mkRelDir "app"))]

    itWithTempDir' "an exclude naming an ancestor directory also excludes the implicit path member" $ \dir -> do
      writeTomlAt dir "[workspace]\nmembers = [\"app\"]\nexclude = [\"libs\"]\n"
      writeTomlAt (dir </> $(mkRelDir "app")) "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\nhelper = { path = \"../libs/helper\" }\n"
      writeTomlAt (dir </> $(mkRelDir "libs/helper")) "[package]\nname = \"helper\"\nversion = \"0.1.0\"\n"
      ms <- enumerateWorkspaceMembers dir
      ms `shouldBe'` [WorkspaceMember "app" (dir </> $(mkRelDir "app"))]

    itWithTempDir' "an explicit member entry beats an exclude naming its ancestor directory" $ \dir -> do
      writeTomlAt dir "[workspace]\nmembers = [\"app\", \"libs/helper\"]\nexclude = [\"libs\"]\n"
      writeTomlAt (dir </> $(mkRelDir "app")) "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\nhelper = { path = \"../libs/helper\" }\n"
      writeTomlAt (dir </> $(mkRelDir "libs/helper")) "[package]\nname = \"helper\"\nversion = \"0.1.0\"\n"
      ms <- enumerateWorkspaceMembers dir
      ms
        `shouldBe'` [ WorkspaceMember "app" (dir </> $(mkRelDir "app"))
                    , WorkspaceMember "helper" (dir </> $(mkRelDir "libs/helper"))
                    ]

    itWithTempDir' "the manifest walk skips hidden directories and node_modules" $ \dir -> do
      writeTomlAt dir "[workspace]\nmembers = [\"**\"]\n"
      writeTomlAt (dir </> $(mkRelDir "crates/app")) "[package]\nname = \"app\"\nversion = \"0.1.0\"\n"
      writeTomlAt (dir </> $(mkRelDir ".hidden")) "[package]\nname = \"hidden\"\nversion = \"0.1.0\"\n"
      writeTomlAt (dir </> $(mkRelDir "node_modules")) "[package]\nname = \"nm\"\nversion = \"0.1.0\"\n"
      ms <- enumerateWorkspaceMembers dir
      ms `shouldBe'` [WorkspaceMember "app" (dir </> $(mkRelDir "crates/app"))]

    itWithTempDir' "an unbalanced brace member entry warns instead of crashing" $ \dir -> do
      writeTomlAt dir "[workspace]\nmembers = [\"crates/{a,b\"]\n"
      result <- errorBoundary $ enumerateWorkspaceMembers dir
      case result of
        Failure _ _ -> expectationFailure' "expected member enumeration to succeed with a warning"
        Success ws ms -> do
          ms `shouldBe'` []
          case renderSuccess ws mempty of
            Nothing -> expectationFailure' "expected an unresolvable-member warning"
            Just rendered ->
              renderIt rendered `shouldSatisfy'` Text.isInfixOf "member entry 'crates/{a,b' did not resolve to a manifest with a [package] table"

    itWithTempDir' "an absolute workspace member entry is resolved as absolute" $ \dir -> do
      let wsDir = dir </> $(mkRelDir "ws")
          siblingDir = dir </> $(mkRelDir "sibling")
      writeTomlAt wsDir ("[workspace]\nmembers = [\"" <> tomlEscape (toText (toFilePath siblingDir)) <> "\"]\n")
      writeTomlAt siblingDir "[package]\nname = \"sibling\"\nversion = \"0.1.0\"\n"
      ms <- enumerateWorkspaceMembers wsDir
      ms `shouldBe'` [WorkspaceMember "sibling" siblingDir]

    itWithTempDir' "an absolute path dependency resolves to that absolute path" $ \dir -> do
      let appDir = dir </> $(mkRelDir "app")
          libDir = dir </> $(mkRelDir "lib")
      writeTomlAt appDir ("[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\nlibdep = { path = \"" <> tomlEscape (toText (toFilePath libDir)) <> "\" }\n")
      writeTomlAt libDir "[package]\nname = \"libdep\"\nversion = \"0.1.0\"\n"
      ms <- enumerateWorkspaceMembers appDir
      analysis <- analyzeManifests appDir ms
      localPathDir analysis "libdep" `shouldBe'` Just libDir

    itWithTempDir' "a versionless path declaration and a same-source versioned build declaration keep both kinds" $ \dir -> do
      writeTomlAt
        dir
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\nfoo = { path = \"libs/foo\" }\n\n[build-dependencies]\nfoo = { path = \"libs/foo\", version = \"1.2.3\" }\n"
      writeTomlAt (dir </> $(mkRelDir "libs/foo")) "[package]\nname = \"foo\"\nversion = \"1.2.3\"\n"
      let lockText =
            "version = 3\n"
              <> "\n[[package]]\nname = \"app\"\nversion = \"0.1.0\"\ndependencies = [\"foo 1.2.3\"]\n"
              <> "\n[[package]]\nname = \"foo\"\nversion = \"1.2.3\"\n"
      members <- enumerateWorkspaceMembers dir
      analysis <- analyzeManifests dir members
      case parseCargoLock lockText of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          let appPid = PackageId "app" "0.1.0" (sourceUrl "path+file://" dir)
              fooDir = dir </> $(mkRelDir "libs/foo")
              fooPid = PackageId "foo" "1.2.3" (sourceUrl "file://" fooDir)
              meta = lockfileToMetadata lock members analysis
              expected =
                CargoMetadata
                  [ Package "app" "0.1.0" appPid Nothing Nothing [] Nothing
                  , Package "foo" "1.2.3" fooPid Nothing Nothing [] Nothing
                  ]
                  [appPid]
                  ( Resolve
                      [ ResolveNode appPid [NodeDependency fooPid [nullKind, devKind "build"]]
                      , ResolveNode fooPid []
                      ]
                  )
          meta `shouldBe'` expected
          let graph = buildGraph False meta
              fooDep = mkDep (fileUrlPath fooDir) "1.2.3" UnresolvedPathType [EnvProduction, EnvDevelopment]
          expectDeps' [fooDep] graph
          expectDirect' [fooDep] graph

    itWithTempDir' "same-named local path packages keep distinct directories and traverse both" $ \dir -> do
      writeTomlAt dir "[workspace]\nmembers = [\"app\", \"helper\"]\nexclude = [\"libs\"]\n"
      writeTomlAt (dir </> $(mkRelDir "app")) "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n[build-dependencies]\nfoo = { path = \"../libs/foo-v1\" }\n"
      writeTomlAt (dir </> $(mkRelDir "helper")) "[package]\nname = \"helper\"\nversion = \"0.1.0\"\n\n[dependencies]\nfoo = { path = \"../libs/foo-v2\" }\n"
      writeTomlAt (dir </> $(mkRelDir "libs/foo-v1")) "[package]\nname = \"foo\"\nversion = \"1.0.0\"\n"
      writeTomlAt (dir </> $(mkRelDir "libs/foo-v2")) "[package]\nname = \"foo\"\nversion = \"2.0.0\"\n\n[dependencies]\nbar = { path = \"../bar\" }\n"
      writeTomlAt (dir </> $(mkRelDir "libs/bar")) "[package]\nname = \"bar\"\nversion = \"0.1.0\"\n"
      let lockText =
            "version = 3\n"
              <> "\n[[package]]\nname = \"app\"\nversion = \"0.1.0\"\ndependencies = [\"foo 1.0.0\"]\n"
              <> "\n[[package]]\nname = \"helper\"\nversion = \"0.1.0\"\ndependencies = [\"foo 2.0.0\"]\n"
              <> "\n[[package]]\nname = \"foo\"\nversion = \"1.0.0\"\n"
              <> "\n[[package]]\nname = \"foo\"\nversion = \"2.0.0\"\ndependencies = [\"bar 0.1.0\"]\n"
              <> "\n[[package]]\nname = \"bar\"\nversion = \"0.1.0\"\n"
      members <- enumerateWorkspaceMembers dir
      let appDir = dir </> $(mkRelDir "app")
          helperDir = dir </> $(mkRelDir "helper")
          fooV1Dir = dir </> $(mkRelDir "libs/foo-v1")
          fooV2Dir = dir </> $(mkRelDir "libs/foo-v2")
          barDir = dir </> $(mkRelDir "libs/bar")
      members `shouldBe'` [WorkspaceMember "app" appDir, WorkspaceMember "helper" helperDir]
      analysis <- analyzeManifests dir members
      manifestLocalPackages analysis
        `shouldMatchList'` [ LocalPackage "foo" (Just "1.0.0") fooV1Dir
                           , LocalPackage "foo" (Just "2.0.0") fooV2Dir
                           , LocalPackage "bar" (Just "0.1.0") barDir
                           ]
      case parseCargoLock lockText of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          let appPid = PackageId "app" "0.1.0" (sourceUrl "path+file://" appDir)
              helperPid = PackageId "helper" "0.1.0" (sourceUrl "path+file://" helperDir)
              foo1Pid = PackageId "foo" "1.0.0" (sourceUrl "file://" fooV1Dir)
              foo2Pid = PackageId "foo" "2.0.0" (sourceUrl "file://" fooV2Dir)
              barPid = PackageId "bar" "0.1.0" (sourceUrl "file://" barDir)
              meta = lockfileToMetadata lock members analysis
              expected =
                CargoMetadata
                  [ Package "app" "0.1.0" appPid Nothing Nothing [] Nothing
                  , Package "helper" "0.1.0" helperPid Nothing Nothing [] Nothing
                  , Package "foo" "1.0.0" foo1Pid Nothing Nothing [] Nothing
                  , Package "foo" "2.0.0" foo2Pid Nothing Nothing [] Nothing
                  , Package "bar" "0.1.0" barPid Nothing Nothing [] Nothing
                  ]
                  [appPid, helperPid]
                  ( Resolve
                      [ ResolveNode appPid [NodeDependency foo1Pid [devKind "build"]]
                      , ResolveNode helperPid [NodeDependency foo2Pid [nullKind]]
                      , ResolveNode foo1Pid []
                      , ResolveNode foo2Pid [NodeDependency barPid [nullKind]]
                      , ResolveNode barPid []
                      ]
                  )
          meta `shouldBe'` expected
          let graph = buildGraph False meta
              foo1Dep = mkDep (fileUrlPath fooV1Dir) "1.0.0" UnresolvedPathType [EnvDevelopment]
              foo2Dep = mkDep (fileUrlPath fooV2Dir) "2.0.0" UnresolvedPathType [EnvProduction]
              barDep = mkDep (fileUrlPath barDir) "0.1.0" UnresolvedPathType [EnvProduction]
          expectDeps' [foo1Dep, foo2Dep, barDep] graph
          expectDirect' [foo1Dep, foo2Dep] graph
          expectEdge' graph foo2Dep barDep
          Graphing.edgesList graph `shouldNotContain'` [(foo1Dep, barDep)]

    itWithTempDir' "same-named member and excluded path package stay distinct by version" $ \dir -> do
      writeTomlAt dir "[workspace]\nmembers = [\"app\", \"libs/foo-v1\"]\nexclude = [\"libs/foo-v2\"]\n"
      writeTomlAt (dir </> $(mkRelDir "app")) "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\nfoo = { path = \"../libs/foo-v2\" }\n"
      -- foo-v1 omits [package].version: Cargo 1.75+ defaults it to 0.0.0.
      writeTomlAt (dir </> $(mkRelDir "libs/foo-v1")) "[package]\nname = \"foo\"\n"
      writeTomlAt (dir </> $(mkRelDir "libs/foo-v2")) "[package]\nname = \"foo\"\nversion = \"2.0.0\"\n"
      let lockText =
            "version = 3\n"
              <> "\n[[package]]\nname = \"app\"\nversion = \"0.1.0\"\ndependencies = [\"foo 2.0.0\"]\n"
              <> "\n[[package]]\nname = \"foo\"\nversion = \"0.0.0\"\n"
              <> "\n[[package]]\nname = \"foo\"\nversion = \"2.0.0\"\n"
          appDir = dir </> $(mkRelDir "app")
          fooV1Dir = dir </> $(mkRelDir "libs/foo-v1")
          fooV2Dir = dir </> $(mkRelDir "libs/foo-v2")
      members <- enumerateWorkspaceMembers dir
      members `shouldBe'` [WorkspaceMember "app" appDir, WorkspaceMember "foo" fooV1Dir]
      analysis <- analyzeManifests dir members
      Map.lookup "app" (manifestMemberVersions analysis) `shouldBe'` Just (Just "0.1.0")
      Map.lookup "foo" (manifestMemberVersions analysis) `shouldBe'` Just (Just "0.0.0")
      case parseCargoLock lockText of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          let appPid = PackageId "app" "0.1.0" (sourceUrl "path+file://" appDir)
              foo1Pid = PackageId "foo" "0.0.0" (sourceUrl "path+file://" fooV1Dir)
              foo2Pid = PackageId "foo" "2.0.0" (sourceUrl "file://" fooV2Dir)
              meta = lockfileToMetadata lock members analysis
              expected =
                CargoMetadata
                  [ Package "app" "0.1.0" appPid Nothing Nothing [] Nothing
                  , Package "foo" "0.0.0" foo1Pid Nothing Nothing [] Nothing
                  , Package "foo" "2.0.0" foo2Pid Nothing Nothing [] Nothing
                  ]
                  [appPid, foo1Pid]
                  ( Resolve
                      [ ResolveNode appPid [NodeDependency foo2Pid [nullKind]]
                      , ResolveNode foo1Pid []
                      , ResolveNode foo2Pid []
                      ]
                  )
          meta `shouldBe'` expected
          metadataWorkspaceMembers meta `shouldBe'` [appPid, foo1Pid]
          let graph = buildGraph False meta
              foo2Dep = mkDep (fileUrlPath fooV2Dir) "2.0.0" UnresolvedPathType [EnvProduction]
          expectDeps' [foo2Dep] graph
          expectDirect' [foo2Dep] graph
          map dependencyName (Graphing.directList graph) `shouldNotContain'` [fileUrlPath fooV1Dir]

    itWithTempDir' "omitted [package].version defaults to 0.0.0 while failed workspace inheritance stays Nothing" $ \dir -> do
      writeTomlAt dir "[workspace]\nmembers = [\"a\", \"b\"]\n"
      writeTomlAt (dir </> $(mkRelDir "a")) "[package]\nname = \"a\"\n"
      writeTomlAt (dir </> $(mkRelDir "b")) "[package]\nname = \"b\"\nversion.workspace = true\n"
      members <- enumerateWorkspaceMembers dir
      analysis <- analyzeManifests dir members
      Map.lookup "a" (manifestMemberVersions analysis) `shouldBe'` Just (Just "0.0.0")
      Map.lookup "b" (manifestMemberVersions analysis) `shouldBe'` Just Nothing

    itWithTempDir' "lockfileToDeps reports Partial when only the excluded same-named package is locked" $ \dir -> do
      writeTomlAt dir "[workspace]\nmembers = [\"app\", \"libs/foo-v1\"]\nexclude = [\"libs/foo-v2\"]\n"
      writeTomlAt (dir </> $(mkRelDir "app")) "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\nfoo = { path = \"../libs/foo-v2\" }\n"
      writeTomlAt (dir </> $(mkRelDir "libs/foo-v1")) "[package]\nname = \"foo\"\nversion = \"1.0.0\"\n"
      writeTomlAt (dir </> $(mkRelDir "libs/foo-v2")) "[package]\nname = \"foo\"\nversion = \"2.0.0\"\n"
      let lockText =
            "version = 3\n"
              <> "\n[[package]]\nname = \"app\"\nversion = \"0.1.0\"\ndependencies = [\"foo 2.0.0\"]\n"
              <> "\n[[package]]\nname = \"foo\"\nversion = \"2.0.0\"\n"
      case parseCargoLock lockText of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          res <- errorBoundary $ lockfileToDeps False dir lock
          case res of
            Failure _ _ -> expectationFailure' "expected lockfileToDeps to succeed with warnings"
            Success ws (_, breadth) -> do
              breadth `shouldBe'` Partial
              case renderSuccess ws mempty of
                Nothing -> expectationFailure' "expected a missing-member warning"
                Just rendered ->
                  renderIt rendered `shouldSatisfy'` Text.isInfixOf "does not contain workspace member(s): foo"

    it' "a versionless git package converts concretely" $ do
      root <- sendIO $ makeAbsolute $(mkRelDir "test/Cargo/testdata/git_ws")
      members <- enumerateWorkspaceMembers root
      analysis <- analyzeManifests root members
      let appDir = root </> $(mkRelDir "crates/app")
      case parseCargoLock versionlessGitLock of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          unresolvableDeps lock `shouldBe'` []
          let appPid = PackageId "app" "0.1.0" (sourceUrl "path+file://" appDir)
              gitBPid = PackageId "git_dep_b" "*" "git+https://github.com/example/git_dep_b"
              taggedPid = PackageId "git_dep_tagged" "*" "git+https://github.com/example/git_dep_tagged?tag=v1.0.0"
              meta = lockfileToMetadata lock members analysis
              expected =
                CargoMetadata
                  [ Package "app" "0.1.0" appPid Nothing Nothing [] Nothing
                  , Package "git_dep_b" "*" gitBPid Nothing Nothing [] (Just "git+https://github.com/example/git_dep_b#def456abc7890123456789012345678901234abcd")
                  , Package "git_dep_tagged" "*" taggedPid Nothing Nothing [] (Just "git+https://github.com/example/git_dep_tagged?tag=v1.0.0#abc123")
                  ]
                  [appPid]
                  ( Resolve
                      [ ResolveNode appPid [NodeDependency gitBPid [nullKind], NodeDependency taggedPid [nullKind]]
                      , ResolveNode gitBPid []
                      , ResolveNode taggedPid []
                      ]
                  )
          meta `shouldBe'` expected
          let graph = buildGraph True meta
              gitBDep = mkDep "github.com/example/git_dep_b#git_dep_b" "def456abc7890123456789012345678901234abcd" CargoType [EnvProduction]
              -- Cargo rejects versionless lockfile entries; the tagged one
              -- keeps the "*" placeholder from the metadata path.
              taggedDep = mkDep "github.com/example/git_dep_tagged#git_dep_tagged" "*" CargoType [EnvProduction]
          expectDeps' [gitBDep, taggedDep] graph

    itWithTempDir' "lockfileToDeps warns on manifest, lock, missing-member, and unresolvable issues" $ \dir -> do
      writeTomlAt dir "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\nmystery = { workspace = true }\n"
      let lockText =
            "version = 9\n"
              <> "\n[[package]]\nname = \"foo\"\nversion = \"1.0.0\"\nsource = \""
              <> registrySource
              <> "\"\nchecksum = \"aa\"\ndependencies = [\"missing_dep 1.0.0\"]\n"
              -- A registry-sourced crate sharing the member's name does not
              -- satisfy the missing-member check: membership identity is the
              -- source-less entry, not the crate name alone.
              <> "\n[[package]]\nname = \"app\"\nversion = \"0.1.0\"\nsource = \""
              <> registrySource
              <> "\"\nchecksum = \"bb\"\n"
      case parseCargoLock lockText of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          res <- errorBoundary $ lockfileToDeps False dir lock
          case res of
            Failure _ _ -> expectationFailure' "expected lockfileToDeps to succeed with warnings"
            Success ws (_, breadth) -> do
              breadth `shouldBe'` Partial
              case renderSuccess ws mempty of
                Nothing -> expectationFailure' "expected warnings"
                Just rendered -> do
                  let text = renderIt rendered
                  text `shouldSatisfy'` Text.isInfixOf "Cargo.lock version 9 is newer than the latest known lockfile version (4); parsed on a best-effort basis."
                  text `shouldSatisfy'` Text.isInfixOf "does not contain workspace member(s): app; their dependencies are omitted."
                  text `shouldSatisfy'` Text.isInfixOf "references package(s) that match no [[package]] entry; omitted from the dependency graph: missing_dep"
                  text `shouldSatisfy'` Text.isInfixOf "uses workspace inheritance but no matching [workspace.dependencies] entry was found; classified as Production."

    itWithTempDir' "a workspace member absent from the lockfile yields no member ids" $ \dir -> do
      writeTomlAt dir "[package]\nname = \"app\"\nversion = \"0.1.0\"\n"
      members <- enumerateWorkspaceMembers dir
      analysis <- analyzeManifests dir members
      let lockText = "version = 3\n\n[[package]]\nname = \"foo\"\nversion = \"1.0.0\"\nsource = \"" <> registrySource <> "\"\nchecksum = \"aa\"\n"
      case parseCargoLock lockText of
        Left err -> expectationFailure' ("parseCargoLock failed: " ++ show err)
        Right lock -> do
          let meta = lockfileToMetadata lock members analysis
          metadataWorkspaceMembers meta `shouldBe'` []
