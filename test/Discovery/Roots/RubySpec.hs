{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.RubySpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Discovery.Roots.RootsUtil (mkMarker)
import Path (mkRelFile)
import Strategy.Bundler (BundlerProject)
import Test.Effect
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (BundlerProjectType))

spec :: Spec
spec = describe "Discovery.Roots.Ruby" $ do
  it' "Gemfile yields a Bundler root" $
    withTempDir "roots-ruby-bundler" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "Gemfile")
      roots <- projectRoots (Proxy :: Proxy BundlerProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir BundlerProjectType f]

  it' "a directory with no Gemfile yields no Bundler roots" $
    withTempDir "roots-ruby-bundler-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy BundlerProject) tmpDir [f]
      roots `shouldBe'` []
