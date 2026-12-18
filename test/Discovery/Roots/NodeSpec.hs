{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.NodeSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Discovery.Roots.RootsUtil (mkMarker)
import Path (mkRelFile)
import Strategy.Node (NodeProject)
import Test.Effect
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (NpmProjectType))

spec :: Spec
spec = describe "Discovery.Roots.Node" $ do
  it' "package.json yields a Node root tagged npm" $
    withTempDir "roots-node" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "package.json")
      roots <- projectRoots (Proxy :: Proxy NodeProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir NpmProjectType f]

  it' "a directory with no package.json yields no Node roots" $
    withTempDir "roots-node-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy NodeProject) tmpDir [f]
      roots `shouldBe'` []
