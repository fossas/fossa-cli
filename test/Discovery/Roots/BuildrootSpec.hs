{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.BuildrootSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.ByteString (ByteString)
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Discovery.Roots.RootsUtil (mkFile, mkMarker)
import Path (mkRelFile, (</>))
import Strategy.Buildroot (BuildrootProject)
import Test.Effect
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (BuildrootProjectType))

-- | A configured Buildroot tree's @.config@ header (only the start is read).
buildrootConfig :: ByteString
buildrootConfig =
  "#\n# Automatically generated file; DO NOT EDIT.\n# Buildroot 2025.02.18 Configuration\n#\nBR2_HAVE_DOT_CONFIG=y\n"

-- | A kernel @.config@: same Kconfig comment block, different owner — the
-- header check must rule it out.
kernelConfig :: ByteString
kernelConfig =
  "#\n# Automatically generated file; DO NOT EDIT.\n# Linux/x86 6.12.27 Kernel Configuration\n#\n"

spec :: Spec
spec = describe "Discovery.Roots.Buildroot" $ do
  it' "a Buildroot .config header plus Makefile makes a root marked by .config" $
    withTempDir "roots-buildroot" $ \tmpDir -> do
      config <- sendIO $ mkFile tmpDir $(mkRelFile ".config") buildrootConfig
      makefile <- sendIO $ mkMarker tmpDir $(mkRelFile "Makefile")
      roots <- projectRoots (Proxy :: Proxy BuildrootProject) tmpDir [config, makefile]
      roots `shouldBe'` [ProjectRoot tmpDir BuildrootProjectType config]

  it' "a kernel .config header is a definite negative: no root" $
    withTempDir "roots-buildroot-kernel" $ \tmpDir -> do
      config <- sendIO $ mkFile tmpDir $(mkRelFile ".config") kernelConfig
      makefile <- sendIO $ mkMarker tmpDir $(mkRelFile "Makefile")
      roots <- projectRoots (Proxy :: Proxy BuildrootProject) tmpDir [config, makefile]
      roots `shouldBe'` []

  it' "a .config without a Makefile yields no root (the conjunction)" $
    withTempDir "roots-buildroot-no-makefile" $ \tmpDir -> do
      config <- sendIO $ mkFile tmpDir $(mkRelFile ".config") buildrootConfig
      roots <- projectRoots (Proxy :: Proxy BuildrootProject) tmpDir [config]
      roots `shouldBe'` []

  it' "an unreadable .config fails open: a root, no crash" $
    withTempDir "roots-buildroot-missing" $ \tmpDir -> do
      -- The listing names a .config that is not on disk (a file that
      -- vanished after listing, a dangling symlink): the read fails, and
      -- root detection fails open — the root is claimed with a diagnostic —
      -- rather than refusing or crashing.
      let missing = tmpDir </> $(mkRelFile ".config")
      makefile <- sendIO $ mkMarker tmpDir $(mkRelFile "Makefile")
      roots <- projectRoots (Proxy :: Proxy BuildrootProject) tmpDir [missing, makefile]
      roots `shouldBe'` [ProjectRoot tmpDir BuildrootProjectType missing]

  it' "a directory with no Buildroot markers yields no roots" $
    withTempDir "roots-buildroot-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy BuildrootProject) tmpDir [f]
      roots `shouldBe'` []
