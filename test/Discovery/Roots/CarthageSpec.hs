{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.CarthageSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Discovery.Roots.RootsUtil (mkMarker)
import Path (mkRelFile)
import Strategy.Carthage (CarthageProject)
import Test.Effect
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (CarthageProjectType))

spec :: Spec
spec = describe "Discovery.Roots.Carthage" $ do
  it' "a Cartfile.resolved yields a root marked by it" $
    withTempDir "roots-carthage" $ \tmpDir -> do
      lock <- sendIO $ mkMarker tmpDir $(mkRelFile "Cartfile.resolved")
      roots <- projectRoots (Proxy :: Proxy CarthageProject) tmpDir [lock]
      roots `shouldBe'` [ProjectRoot tmpDir CarthageProjectType lock]

  it' "a bare Cartfile is not a root: Carthage discovery ignores it" $
    withTempDir "roots-carthage-manifest-only" $ \tmpDir -> do
      -- Code wins over the Cocoapods-shaped manifest+lock pairing: the
      -- Carthage discoverVisitor fires on Cartfile.resolved only, so the
      -- root instance does too.
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "Cartfile")
      roots <- projectRoots (Proxy :: Proxy CarthageProject) tmpDir [f]
      roots `shouldBe'` []

  it' "a directory with neither file yields no roots" $
    withTempDir "roots-carthage-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy CarthageProject) tmpDir [f]
      roots `shouldBe'` []
