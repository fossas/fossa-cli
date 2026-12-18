{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.NodeSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Discovery.Roots.RootsUtil (mkFile, mkMarker)
import Path (mkRelFile, (</>))
import Strategy.Node (NodeProject)
import Test.Effect
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (NpmProjectType))

spec :: Spec
spec = describe "Discovery.Roots.Node" $ do
  it' "package.json yields a Node root tagged npm" $
    withTempDir "roots-node" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "package.json")
      roots <- projectRoots (Proxy :: Proxy NodeProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir NpmProjectType f]

  it' "a directory with no package.json yields no Node roots" $
    withTempDir "roots-node-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy NodeProject) tmpDir [f]
      roots `shouldBe'` []

  it' "pnpm-workspace.yaml alongside package.json does not change the root (the marker stays package.json)" $
    withTempDir "roots-node-pnpm" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "package.json")
      w <- sendIO $ mkMarker tmpDir $(mkRelFile "pnpm-workspace.yaml")
      roots <- projectRoots (Proxy :: Proxy NodeProject) tmpDir [f, w]
      roots `shouldBe'` [ProjectRoot tmpDir NpmProjectType f]

  it' "pnpm-workspace.yaml alone yields no Node root (the marker stays package.json)" $
    withTempDir "roots-node-pnpm-alone" $ \tmpDir -> do
      w <- sendIO $ mkMarker tmpDir $(mkRelFile "pnpm-workspace.yaml")
      roots <- projectRoots (Proxy :: Proxy NodeProject) tmpDir [w]
      roots `shouldBe'` []

  it' "a non-empty workspaces array does not change root detection (no content read)" $
    withTempDir "roots-node-workspaces-array" $ \tmpDir -> do
      f <- sendIO $ mkFile tmpDir $(mkRelFile "package.json") "{\"workspaces\": [\"packages/*\"]}"
      roots <- projectRoots (Proxy :: Proxy NodeProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir NpmProjectType f]

  it' "an object-form workspaces field (yarn/bun) does not change root detection" $
    withTempDir "roots-node-workspaces-object" $ \tmpDir -> do
      f <- sendIO $ mkFile tmpDir $(mkRelFile "package.json") "{\"workspaces\": {\"packages\": [\"packages/*\"]}}"
      roots <- projectRoots (Proxy :: Proxy NodeProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir NpmProjectType f]

  it' "an empty workspaces array yields a Node root" $
    withTempDir "roots-node-workspaces-empty" $ \tmpDir -> do
      f <- sendIO $ mkFile tmpDir $(mkRelFile "package.json") "{\"workspaces\": []}"
      roots <- projectRoots (Proxy :: Proxy NodeProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir NpmProjectType f]

  it' "a workspaces object without packages yields a Node root" $
    withTempDir "roots-node-workspaces-no-packages" $ \tmpDir -> do
      f <- sendIO $ mkFile tmpDir $(mkRelFile "package.json") "{\"workspaces\": {\"nohoist\": [\"left-pad\"]}}"
      roots <- projectRoots (Proxy :: Proxy NodeProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir NpmProjectType f]

  it' "a package.json without a workspaces field yields a Node root" $
    withTempDir "roots-node-no-workspaces" $ \tmpDir -> do
      f <- sendIO $ mkFile tmpDir $(mkRelFile "package.json") "{\"name\": \"lib\"}"
      roots <- projectRoots (Proxy :: Proxy NodeProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir NpmProjectType f]

  it' "unparseable JSON still yields a root (detection reads no content)" $
    withTempDir "roots-node-bad-json" $ \tmpDir -> do
      f <- sendIO $ mkFile tmpDir $(mkRelFile "package.json") "not json at all"
      roots <- projectRoots (Proxy :: Proxy NodeProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir NpmProjectType f]

  it' "an unreadable package.json still yields a root (detection is filename-only)" $
    withTempDir "roots-node-missing" $ \tmpDir -> do
      -- The listing names a manifest that is not on disk (a file that
      -- vanished after listing, a dangling symlink): detection is a
      -- filename check, so the root is claimed rather than skipped.
      let missing = tmpDir </> $(mkRelFile "package.json")
      roots <- projectRoots (Proxy :: Proxy NodeProject) tmpDir [missing]
      roots `shouldBe'` [ProjectRoot tmpDir NpmProjectType missing]
