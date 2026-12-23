{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.HaskellStackSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Discovery.Roots.RootsUtil (mkMarker)
import Path (mkRelFile)
import Strategy.Haskell.Stack (StackProject)
import Test.Effect
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (StackProjectType))

spec :: Spec
spec = describe "Discovery.Roots.HaskellStack" $ do
  it' "stack.yaml yields a Stack root" $
    withTempDir "roots-haskell-stack" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "stack.yaml")
      roots <- projectRoots (Proxy :: Proxy StackProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir StackProjectType f]

  it' "a directory with no stack.yaml yields no Stack roots" $
    withTempDir "roots-haskell-stack-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy StackProject) tmpDir [f]
      roots `shouldBe'` []
