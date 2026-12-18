{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.RepoManifestSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Discovery.Roots.RootsUtil (mkDir, mkFile, mkMarker)
import Path (mkRelDir, mkRelFile, (</>))
import Strategy.Googlesource.RepoManifest (RepoManifestProject)
import Test.Effect
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (RepoManifestProjectType))

spec :: Spec
spec = describe "Discovery.Roots.RepoManifest" $ do
  it' "a .repo directory makes the directory a root marked by .repo" $
    withTempDir "roots-repo-manifest" $ \tmpDir -> do
      sendIO $ mkDir tmpDir $(mkRelDir ".repo")
      let marker = tmpDir </> $(mkRelFile ".repo")
      roots <- projectRoots (Proxy :: Proxy RepoManifestProject) tmpDir []
      roots `shouldBe'` [ProjectRoot tmpDir RepoManifestProjectType marker]

  it' "the manifest XML below .repo is invisible to the listing; the peek still finds the root" $
    withTempDir "roots-repo-manifest-nested" $ \tmpDir -> do
      manifests <- sendIO $ mkDir tmpDir $(mkRelDir ".repo/manifests")
      sendIO $ mkFile manifests $(mkRelFile "manifest.xml") "<manifest/>"
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy RepoManifestProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir RepoManifestProjectType (tmpDir </> $(mkRelFile ".repo"))]

  it' "a directory without .repo yields no RepoManifest roots" $
    withTempDir "roots-repo-manifest-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy RepoManifestProject) tmpDir [f]
      roots `shouldBe'` []
