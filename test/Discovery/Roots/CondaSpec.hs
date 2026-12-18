{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.CondaSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Discovery.Roots.RootsUtil (mkMarker)
import Path (mkRelFile)
import Strategy.Conda (CondaProject)
import Test.Effect
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (CondaProjectType))

spec :: Spec
spec = describe "Discovery.Roots.Conda" $ do
  it' "environment.yml yields a Conda root" $
    withTempDir "roots-conda" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "environment.yml")
      roots <- projectRoots (Proxy :: Proxy CondaProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir CondaProjectType f]

  it' "a directory with no environment.yml yields no Conda roots" $
    withTempDir "roots-conda-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy CondaProject) tmpDir [f]
      roots `shouldBe'` []
