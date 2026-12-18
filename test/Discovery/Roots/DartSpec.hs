{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.DartSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Discovery.Roots.RootsUtil (mkMarker)
import Path (mkRelFile)
import Strategy.Pub (PubProject)
import Test.Effect
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (PubProjectType))

spec :: Spec
spec = describe "Discovery.Roots.Dart" $ do
  it' "pubspec.yaml yields a Pub root" $
    withTempDir "roots-dart-pub" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "pubspec.yaml")
      roots <- projectRoots (Proxy :: Proxy PubProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir PubProjectType f]

  it' "a directory with no pubspec.yaml yields no Pub roots" $
    withTempDir "roots-dart-pub-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy PubProject) tmpDir [f]
      roots `shouldBe'` []
