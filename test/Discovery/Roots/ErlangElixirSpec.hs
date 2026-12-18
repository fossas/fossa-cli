{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.ErlangElixirSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Discovery.Roots.RootsUtil (mkMarker)
import Path (mkRelFile)
import Strategy.Mix (MixProject)
import Strategy.Rebar3 (RebarProject)
import Test.Effect
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (MixProjectType, Rebar3ProjectType))

spec :: Spec
spec = describe "Discovery.Roots.ErlangElixir" $ do
  it' "rebar.config yields a Rebar3 root" $
    withTempDir "roots-beam-rebar3" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "rebar.config")
      roots <- projectRoots (Proxy :: Proxy RebarProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir Rebar3ProjectType f]

  it' "a directory with no rebar.config yields no Rebar3 roots" $
    withTempDir "roots-beam-rebar3-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy RebarProject) tmpDir [f]
      roots `shouldBe'` []

  it' "mix.exs yields a Mix root" $
    withTempDir "roots-beam-mix" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "mix.exs")
      roots <- projectRoots (Proxy :: Proxy MixProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir MixProjectType f]

  it' "a directory with no mix.exs yields no Mix roots" $
    withTempDir "roots-beam-mix-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy MixProject) tmpDir [f]
      roots `shouldBe'` []
