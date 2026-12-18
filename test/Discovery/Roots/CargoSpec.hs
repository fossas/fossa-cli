{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.CargoSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Discovery.Roots.RootsUtil (mkFile, mkMarker)
import Path (mkRelFile, (</>))
import Strategy.Cargo (CargoProject)
import Test.Effect
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (CargoProjectType))

spec :: Spec
spec = describe "Discovery.Roots.Cargo" $ do
  it' "a [workspace] manifest is a Cargo root like any other — detection reads no content" $
    withTempDir "roots-cargo-workspace" $ \tmpDir -> do
      f <- sendIO $ mkFile tmpDir $(mkRelFile "Cargo.toml") "[workspace]\nmembers = [\"crates/lib\"]\n"
      roots <- projectRoots (Proxy :: Proxy CargoProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir CargoProjectType f]

  it' "a workspace-only manifest (no [package]) is still a root" $
    withTempDir "roots-cargo-workspace-only" $ \tmpDir -> do
      f <- sendIO $ mkFile tmpDir $(mkRelFile "Cargo.toml") "[workspace]\n"
      roots <- projectRoots (Proxy :: Proxy CargoProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir CargoProjectType f]

  it' "a plain [package] manifest yields a Cargo root" $
    withTempDir "roots-cargo-package" $ \tmpDir -> do
      f <- sendIO $ mkFile tmpDir $(mkRelFile "Cargo.toml") "[package]\nname = \"lib\"\n"
      roots <- projectRoots (Proxy :: Proxy CargoProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir CargoProjectType f]

  it' "a directory with no Cargo.toml yields no Cargo roots" $
    withTempDir "roots-cargo-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy CargoProject) tmpDir [f]
      roots `shouldBe'` []

  it' "a commented # [workspace] is still a root (detection reads no content)" $
    withTempDir "roots-cargo-commented" $ \tmpDir -> do
      f <- sendIO $ mkFile tmpDir $(mkRelFile "Cargo.toml") "# [workspace]\n[package]\nname = \"lib\"\n"
      roots <- projectRoots (Proxy :: Proxy CargoProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir CargoProjectType f]

  it' "unparseable TOML still yields a root (detection reads no content)" $
    withTempDir "roots-cargo-bad-toml" $ \tmpDir -> do
      f <- sendIO $ mkFile tmpDir $(mkRelFile "Cargo.toml") "[package\nname = \"lib\"\n"
      roots <- projectRoots (Proxy :: Proxy CargoProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir CargoProjectType f]

  it' "an unreadable manifest still yields a root (detection is filename-only)" $
    withTempDir "roots-cargo-missing" $ \tmpDir -> do
      -- The listing names a manifest that is not on disk (a file that
      -- vanished after listing, a dangling symlink): detection is a
      -- filename check, so the root is claimed rather than skipped.
      let missing = tmpDir </> $(mkRelFile "Cargo.toml")
      roots <- projectRoots (Proxy :: Proxy CargoProject) tmpDir [missing]
      roots `shouldBe'` [ProjectRoot tmpDir CargoProjectType missing]
