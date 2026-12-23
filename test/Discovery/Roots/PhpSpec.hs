{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.PhpSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Discovery.Roots.RootsUtil (mkMarker)
import Path (mkRelFile)
import Strategy.Composer (ComposerProject)
import Test.Effect
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (ComposerProjectType))

spec :: Spec
spec = describe "Discovery.Roots.Php" $ do
  it' "composer.json yields a Composer root" $
    withTempDir "roots-php-composer" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "composer.json")
      roots <- projectRoots (Proxy :: Proxy ComposerProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir ComposerProjectType f]

  it' "a directory with no composer.json yields no Composer roots" $
    withTempDir "roots-php-composer-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy ComposerProject) tmpDir [f]
      roots `shouldBe'` []
