{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.SwiftSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Discovery.Roots.RootsUtil (mkMarker)
import Path (mkRelFile)
import Strategy.SwiftPM (SwiftProject)
import Test.Effect
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (SwiftProjectType))

spec :: Spec
spec = describe "Discovery.Roots.Swift" $ do
  it' "Package.swift yields a SwiftPM root" $
    withTempDir "roots-swift" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "Package.swift")
      roots <- projectRoots (Proxy :: Proxy SwiftProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir SwiftProjectType f]

  it' "a directory with no Package.swift yields no SwiftPM roots" $
    withTempDir "roots-swift-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy SwiftProject) tmpDir [f]
      roots `shouldBe'` []
