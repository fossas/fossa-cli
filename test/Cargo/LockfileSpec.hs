{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Cargo.LockfileSpec (
  spec,
) where

import Control.Effect.Diagnostics (errorBoundary)
import Control.Effect.Lift (sendIO)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import Diag.Result (Result (..), renderSuccess)
import Effect.Logger (renderIt)
import Path (mkRelDir, (</>))
import Path.IO (makeAbsolute)
import Strategy.Cargo.Lock (
  DepKind (..),
  ManifestAnalysis (..),
  WorkspaceMember (..),
  analyzeManifests,
  enumerateWorkspaceMembers,
  reqSatisfies,
 )
import Test.Effect (expectationFailure', it', shouldBe', shouldContain', shouldSatisfy')
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
  memberEnumerationSpecs
  kindAnalysisSpecs
  reqSatisfiesSpecs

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
          pd = manifestPathDeps analysis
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
      Map.lookup "my_local" pd `shouldBe'` Just myLocalExpected
      manifestWarnings analysis `shouldContain'` ["Cargo manifest dependency 'mystery' uses workspace inheritance but no matching [workspace.dependencies] entry was found; classified as Production."]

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

    it "= is an exact match with missing components zero-padded" $ do
      reqSatisfies "=1.2" "1.2.0" `shouldBe` True
      reqSatisfies "=1.2" "1.2.1" `shouldBe` False

    it ">= and < compare against the zero-padded requirement version" $ do
      reqSatisfies ">=1.2" "1.9.9" `shouldBe` True
      reqSatisfies "<2" "1.9.9" `shouldBe` True
      reqSatisfies "<2" "2.0.0" `shouldBe` False

    it "a comma-joined requirement is an AND of its parts" $ do
      reqSatisfies "1.2, <1.2.5" "1.2.3" `shouldBe` True
      reqSatisfies "1.2, <1.2.5" "1.2.9" `shouldBe` False

    it "an unparseable requirement or resolved version is a non-match" $ do
      reqSatisfies "bogus" "1.0.0" `shouldBe` False
      reqSatisfies "1.2, nonsense" "1.2.3" `shouldBe` False
      reqSatisfies "1.0" "not-a-version" `shouldBe` False

    it "a requirement without a prerelease never matches a prerelease resolution" $ do
      reqSatisfies "=1.2.3" "1.2.3-beta" `shouldBe` False
      -- Requirement-side prereleases are not parsed, so the conservative
      -- fallback (False) applies here as well.
      reqSatisfies "1.2.3-beta" "1.2.3-beta" `shouldBe` False
