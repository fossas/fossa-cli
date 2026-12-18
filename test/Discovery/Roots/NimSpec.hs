{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.NimSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Discovery.Roots.RootsUtil (mkMarker)
import Path (mkRelFile)
import Strategy.Nim (NimbleProject)
import Test.Effect
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (NimbleProjectType))

spec :: Spec
spec = describe "Discovery.Roots.Nim" $ do
  it' "nimble.lock yields a Nimble root" $
    withTempDir "roots-nim" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "nimble.lock")
      roots <- projectRoots (Proxy :: Proxy NimbleProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir NimbleProjectType f]

  it' "a directory with no nimble.lock yields no Nimble roots" $
    withTempDir "roots-nim-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy NimbleProject) tmpDir [f]
      roots `shouldBe'` []
