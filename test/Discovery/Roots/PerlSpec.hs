{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.PerlSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Discovery.Roots.RootsUtil (mkMarker)
import Path (mkRelFile)
import Strategy.Perl (PerlProject)
import Test.Effect
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (PerlProjectType))

spec :: Spec
spec = describe "Discovery.Roots.Perl" $ do
  it' "MYMETA.json yields a Perl root" $
    withTempDir "roots-perl" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "MYMETA.json")
      roots <- projectRoots (Proxy :: Proxy PerlProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir PerlProjectType f]

  it' "MYMETA is preferred over META as the marker" $
    withTempDir "roots-perl-preference" $ \tmpDir -> do
      meta <- sendIO $ mkMarker tmpDir $(mkRelFile "META.json")
      mymeta <- sendIO $ mkMarker tmpDir $(mkRelFile "MYMETA.json")
      roots <- projectRoots (Proxy :: Proxy PerlProject) tmpDir [meta, mymeta]
      roots `shouldBe'` [ProjectRoot tmpDir PerlProjectType mymeta]

  it' "a directory with no Perl manifest yields no roots" $
    withTempDir "roots-perl-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy PerlProject) tmpDir [f]
      roots `shouldBe'` []
