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
  it' ".repo/manifests/default.xml makes a root marked by default.xml" $
    withTempDir "roots-repo-manifest" $ \tmpDir -> do
      manifests <- sendIO $ mkDir tmpDir $(mkRelDir ".repo/manifests")
      defaultXml <- sendIO $ mkFile manifests $(mkRelFile "default.xml") "<manifest/>"
      roots <- projectRoots (Proxy :: Proxy RepoManifestProject) tmpDir []
      roots `shouldBe'` [ProjectRoot tmpDir RepoManifestProjectType defaultXml]

  it' "default.xml wins over other XMLs, whatever the listing order" $
    withTempDir "roots-repo-manifest-preference" $ \tmpDir -> do
      manifests <- sendIO $ mkDir tmpDir $(mkRelDir ".repo/manifests")
      defaultXml <- sendIO $ mkFile manifests $(mkRelFile "default.xml") "<manifest/>"
      otherXml <- sendIO $ mkFile manifests $(mkRelFile "zother.xml") "<manifest/>"
      -- The instance ignores the listing and picks from its own peek: the
      -- preference (default.xml first) is deterministic, not listing order.
      roots <- projectRoots (Proxy :: Proxy RepoManifestProject) tmpDir [otherXml]
      roots `shouldBe'` [ProjectRoot tmpDir RepoManifestProjectType defaultXml]

  it' "other.xml alone makes a root marked by it" $
    withTempDir "roots-repo-manifest-other" $ \tmpDir -> do
      manifests <- sendIO $ mkDir tmpDir $(mkRelDir ".repo/manifests")
      otherXml <- sendIO $ mkFile manifests $(mkRelFile "other.xml") "<manifest/>"
      roots <- projectRoots (Proxy :: Proxy RepoManifestProject) tmpDir []
      roots `shouldBe'` [ProjectRoot tmpDir RepoManifestProjectType otherXml]

  it' "two XMLs without default.xml pick the sorted-first, not the listing order" $
    withTempDir "roots-repo-manifest-sorted" $ \tmpDir -> do
      manifests <- sendIO $ mkDir tmpDir $(mkRelDir ".repo/manifests")
      zetaXml <- sendIO $ mkFile manifests $(mkRelFile "zeta.xml") "<manifest/>"
      alphaXml <- sendIO $ mkFile manifests $(mkRelFile "alpha.xml") "<manifest/>"
      -- The listing puts zeta.xml first; the peek sorts, so alpha.xml wins.
      roots <- projectRoots (Proxy :: Proxy RepoManifestProject) tmpDir [zetaXml, alphaXml]
      roots `shouldBe'` [ProjectRoot tmpDir RepoManifestProjectType alphaXml]

  it' ".repo with an empty manifests directory yields no root" $
    withTempDir "roots-repo-manifest-empty-manifests" $ \tmpDir -> do
      _ <- sendIO $ mkDir tmpDir $(mkRelDir ".repo/manifests")
      roots <- projectRoots (Proxy :: Proxy RepoManifestProject) tmpDir []
      roots `shouldBe'` []

  it' ".repo with no XML in manifests yields no root" $
    withTempDir "roots-repo-manifest-no-xml" $ \tmpDir -> do
      manifests <- sendIO $ mkDir tmpDir $(mkRelDir ".repo/manifests")
      _ <- sendIO $ mkFile manifests $(mkRelFile "README.txt") "not a manifest"
      roots <- projectRoots (Proxy :: Proxy RepoManifestProject) tmpDir []
      roots `shouldBe'` []

  it' "an unreadable .repo/manifests fails open: a root marked by .repo, no crash" $
    withTempDir "roots-repo-manifest-unreadable" $ \tmpDir -> do
      -- A file where the manifests directory is needed: the listing fails,
      -- and detection fails open (M2) — the .repo directory path is the best
      -- available marker (a directory wearing Path Abs File, never read).
      _ <- sendIO $ mkDir tmpDir $(mkRelDir ".repo")
      _ <- sendIO $ mkFile tmpDir $(mkRelFile ".repo/manifests") ""
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy RepoManifestProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir RepoManifestProjectType (tmpDir </> $(mkRelFile ".repo"))]

  it' "a directory without .repo yields no RepoManifest roots" $
    withTempDir "roots-repo-manifest-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy RepoManifestProject) tmpDir [f]
      roots `shouldBe'` []
