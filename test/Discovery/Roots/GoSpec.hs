{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.GoSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Discovery.Roots.RootsUtil (mkMarker)
import Path (mkRelFile)
import Strategy.Gomodules (GomodulesProject)
import Test.Effect
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (GomodProjectType))

spec :: Spec
spec = describe "Discovery.Roots.Go" $ do
  it' "go.mod yields a Gomodules root tagged gomod" $
    withTempDir "roots-go" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "go.mod")
      roots <- projectRoots (Proxy :: Proxy GomodulesProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir GomodProjectType f]

  it' "a directory with no go.mod yields no Gomodules roots" $
    withTempDir "roots-go-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy GomodulesProject) tmpDir [f]
      roots `shouldBe'` []
