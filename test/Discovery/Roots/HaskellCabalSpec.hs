{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.HaskellCabalSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Discovery.Roots.RootsUtil (mkMarker)
import Path (mkRelFile)
import Strategy.Haskell.Cabal (CabalProject)
import Test.Effect
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (CabalProjectType))

spec :: Spec
spec = describe "Discovery.Roots.HaskellCabal" $ do
  it' "a *.cabal file yields a Cabal root" $
    withTempDir "roots-haskell-cabal" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "foo.cabal")
      roots <- projectRoots (Proxy :: Proxy CabalProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir CabalProjectType f]

  it' "a file named exactly .cabal is not a Cabal root (empty stem)" $
    withTempDir "roots-haskell-cabal-bare" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile ".cabal")
      roots <- projectRoots (Proxy :: Proxy CabalProject) tmpDir [f]
      roots `shouldBe'` []

  it' "two *.cabal files yield one root marked by the sorted-first" $
    withTempDir "roots-haskell-cabal-two" $ \tmpDir -> do
      b <- sendIO $ mkMarker tmpDir $(mkRelFile "bmod.cabal")
      a <- sendIO $ mkMarker tmpDir $(mkRelFile "amod.cabal")
      -- Listing order (b first) must not decide: sorted-first wins.
      roots <- projectRoots (Proxy :: Proxy CabalProject) tmpDir [b, a]
      roots `shouldBe'` [ProjectRoot tmpDir CabalProjectType a]

  it' "cabal.project alongside a *.cabal file does not change the root (the marker stays the *.cabal file)" $
    withTempDir "roots-haskell-cabal-project" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "foo.cabal")
      p <- sendIO $ mkMarker tmpDir $(mkRelFile "cabal.project")
      roots <- projectRoots (Proxy :: Proxy CabalProject) tmpDir [f, p]
      roots `shouldBe'` [ProjectRoot tmpDir CabalProjectType f]

  it' "cabal.project alone (no *.cabal) is a root marked by itself" $
    withTempDir "roots-haskell-cabal-project-alone" $ \tmpDir -> do
      p <- sendIO $ mkMarker tmpDir $(mkRelFile "cabal.project")
      roots <- projectRoots (Proxy :: Proxy CabalProject) tmpDir [p]
      roots `shouldBe'` [ProjectRoot tmpDir CabalProjectType p]

  it' "a directory with no Cabal manifest yields no roots" $
    withTempDir "roots-haskell-cabal-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy CabalProject) tmpDir [f]
      roots `shouldBe'` []
