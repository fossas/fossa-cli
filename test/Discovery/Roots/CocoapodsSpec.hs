{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.CocoapodsSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Discovery.Roots.RootsUtil (mkMarker)
import Path (mkRelFile)
import Strategy.Cocoapods (CocoapodsProject)
import Test.Effect
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (CocoapodsProjectType))

spec :: Spec
spec = describe "Discovery.Roots.Cocoapods" $ do
  it' "a Podfile yields a root marked by it" $
    withTempDir "roots-cocoapods-podfile" $ \tmpDir -> do
      podfile <- sendIO $ mkMarker tmpDir $(mkRelFile "Podfile")
      roots <- projectRoots (Proxy :: Proxy CocoapodsProject) tmpDir [podfile]
      roots `shouldBe'` [ProjectRoot tmpDir CocoapodsProjectType podfile]

  it' "Podfile and Podfile.lock together mark the Podfile (preference)" $
    withTempDir "roots-cocoapods-both" $ \tmpDir -> do
      podfile <- sendIO $ mkMarker tmpDir $(mkRelFile "Podfile")
      _ <- sendIO $ mkMarker tmpDir $(mkRelFile "Podfile.lock")
      roots <- projectRoots (Proxy :: Proxy CocoapodsProject) tmpDir [podfile]
      roots `shouldBe'` [ProjectRoot tmpDir CocoapodsProjectType podfile]

  it' "a Podfile.lock alone yields a root marked by the lock" $
    withTempDir "roots-cocoapods-lock-only" $ \tmpDir -> do
      lock <- sendIO $ mkMarker tmpDir $(mkRelFile "Podfile.lock")
      roots <- projectRoots (Proxy :: Proxy CocoapodsProject) tmpDir [lock]
      roots `shouldBe'` [ProjectRoot tmpDir CocoapodsProjectType lock]

  it' "a directory with neither file yields no roots" $
    withTempDir "roots-cocoapods-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy CocoapodsProject) tmpDir [f]
      roots `shouldBe'` []
