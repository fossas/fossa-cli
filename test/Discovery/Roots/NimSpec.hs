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
  it' "nimble.lock yields a Nimble root marked by the lock" $
    withTempDir "roots-nim" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "nimble.lock")
      roots <- projectRoots (Proxy :: Proxy NimbleProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir NimbleProjectType f]

  it' "a *.nimble file yields a Nimble root" $
    withTempDir "roots-nim-nimble" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "foo.nimble")
      roots <- projectRoots (Proxy :: Proxy NimbleProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir NimbleProjectType f]

  it' "nimble.lock is preferred over a *.nimble file as the marker" $
    withTempDir "roots-nim-preference" $ \tmpDir -> do
      l <- sendIO $ mkMarker tmpDir $(mkRelFile "nimble.lock")
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "foo.nimble")
      roots <- projectRoots (Proxy :: Proxy NimbleProject) tmpDir [l, f]
      roots `shouldBe'` [ProjectRoot tmpDir NimbleProjectType l]

  it' "a directory with no nimble.lock or *.nimble yields no Nimble roots" $
    withTempDir "roots-nim-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy NimbleProject) tmpDir [f]
      roots `shouldBe'` []
