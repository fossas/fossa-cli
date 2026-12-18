{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.ConanSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Discovery.Roots.RootsUtil (mkMarker)
import Path (mkRelFile)
import Strategy.Conan (ConanProject)
import Test.Effect
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (ConanProjectType))

spec :: Spec
spec = describe "Discovery.Roots.Conan" $ do
  it' "conanfile.py yields a Conan root marked by the .py" $
    withTempDir "roots-conan-py" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "conanfile.py")
      roots <- projectRoots (Proxy :: Proxy ConanProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir ConanProjectType f]

  it' "conanfile.txt alone yields a Conan root marked by the .txt" $
    withTempDir "roots-conan-txt" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "conanfile.txt")
      roots <- projectRoots (Proxy :: Proxy ConanProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir ConanProjectType f]

  it' "conanfile.py is preferred over conanfile.txt as the marker" $
    withTempDir "roots-conan-preference" $ \tmpDir -> do
      t <- sendIO $ mkMarker tmpDir $(mkRelFile "conanfile.txt")
      p <- sendIO $ mkMarker tmpDir $(mkRelFile "conanfile.py")
      roots <- projectRoots (Proxy :: Proxy ConanProject) tmpDir [t, p]
      roots `shouldBe'` [ProjectRoot tmpDir ConanProjectType p]

  it' "a directory with no conanfile yields no roots" $
    withTempDir "roots-conan-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy ConanProject) tmpDir [f]
      roots `shouldBe'` []
