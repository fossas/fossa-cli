{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.FpmSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Discovery.Roots.RootsUtil (mkMarker)
import Path (mkRelFile)
import Strategy.Fpm (FpmProject)
import Test.Effect
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (FpmProjectType))

spec :: Spec
spec = describe "Discovery.Roots.Fpm" $ do
  it' "fpm.toml yields a Fpm root" $
    withTempDir "roots-fortran-fpm" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "fpm.toml")
      roots <- projectRoots (Proxy :: Proxy FpmProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir FpmProjectType f]

  it' "a directory with no fpm.toml yields no Fpm roots" $
    withTempDir "roots-fortran-fpm-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy FpmProject) tmpDir [f]
      roots `shouldBe'` []
