{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.RSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Discovery.Roots.RootsUtil (mkMarker)
import Path (mkRelFile)
import Strategy.R (RProject)
import Test.Effect
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (RProjectType))

spec :: Spec
spec = describe "Discovery.Roots.R" $ do
  it' "renv.lock yields an R root marked by the lock" $
    withTempDir "roots-r-lock" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "renv.lock")
      roots <- projectRoots (Proxy :: Proxy RProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir RProjectType f]

  it' "DESCRIPTION alone yields a R root marked by DESCRIPTION" $
    withTempDir "roots-r-desc" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "DESCRIPTION")
      roots <- projectRoots (Proxy :: Proxy RProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir RProjectType f]

  it' "renv.lock is preferred over DESCRIPTION as the marker" $
    withTempDir "roots-r-preference" $ \tmpDir -> do
      d <- sendIO $ mkMarker tmpDir $(mkRelFile "DESCRIPTION")
      l <- sendIO $ mkMarker tmpDir $(mkRelFile "renv.lock")
      roots <- projectRoots (Proxy :: Proxy RProject) tmpDir [d, l]
      roots `shouldBe'` [ProjectRoot tmpDir RProjectType l]

  it' "a directory with neither renv.lock nor DESCRIPTION yields no roots" $
    withTempDir "roots-r-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy RProject) tmpDir [f]
      roots `shouldBe'` []
