{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Cargo.LockfileSpec (
  spec,
) where

import Control.Effect.Diagnostics (errorBoundary)
import Control.Effect.Lift (sendIO)
import Data.Text qualified as Text
import Diag.Result (Result (..), renderSuccess)
import Effect.Logger (renderIt)
import Path (mkRelDir, (</>))
import Path.IO (makeAbsolute)
import Strategy.Cargo.Lock (
  WorkspaceMember (..),
  enumerateWorkspaceMembers,
 )
import Test.Effect (expectationFailure', it', shouldBe', shouldSatisfy')
import Test.Hspec (Spec, describe)

spec :: Spec
spec = do
  memberEnumerationSpecs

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
