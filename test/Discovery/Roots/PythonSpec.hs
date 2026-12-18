{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.PythonSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Discovery.Roots.RootsUtil (mkMarker)
import Path (mkRelFile)
import Strategy.Pixi (PixiProject)
import Strategy.Python.PDM.Pdm (PdmProject)
import Strategy.Python.Pipenv (PipenvProject)
import Strategy.Python.Poetry (PoetryProject)
import Strategy.Python.Setuptools (SetuptoolsProject)
import Strategy.Python.Uv (UvProject)
import Test.Effect
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (PdmProjectType, PipenvProjectType, PixiProjectType, PoetryProjectType, SetuptoolsProjectType, UvProjectType))

spec :: Spec
spec = describe "Discovery.Roots.Python" $ do
  it' "setup.py yields a Setuptools root" $
    withTempDir "roots-python-setuptools" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "setup.py")
      roots <- projectRoots (Proxy :: Proxy SetuptoolsProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir SetuptoolsProjectType f]

  it' "setup.cfg alone is not a Setuptools root (it is never a discovery trigger)" $
    withTempDir "roots-python-setuptools-cfg" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "setup.cfg")
      roots <- projectRoots (Proxy :: Proxy SetuptoolsProject) tmpDir [f]
      roots `shouldBe'` []

  it' "a directory with no Setuptools manifest yields no roots" $
    withTempDir "roots-python-setuptools-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy SetuptoolsProject) tmpDir [f]
      roots `shouldBe'` []

  it' "Pipfile with Pipfile.lock yields a Pipenv root marked by the Pipfile" $
    withTempDir "roots-python-pipenv" $ \tmpDir -> do
      p <- sendIO $ mkMarker tmpDir $(mkRelFile "Pipfile")
      l <- sendIO $ mkMarker tmpDir $(mkRelFile "Pipfile.lock")
      roots <- projectRoots (Proxy :: Proxy PipenvProject) tmpDir [p, l]
      roots `shouldBe'` [ProjectRoot tmpDir PipenvProjectType p]

  it' "Pipfile without Pipfile.lock yields no Pipenv roots" $
    withTempDir "roots-python-pipenv-nolock" $ \tmpDir -> do
      p <- sendIO $ mkMarker tmpDir $(mkRelFile "Pipfile")
      roots <- projectRoots (Proxy :: Proxy PipenvProject) tmpDir [p]
      roots `shouldBe'` []

  it' "pixi.lock yields a Pixi root" $
    withTempDir "roots-python-pixi" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "pixi.lock")
      roots <- projectRoots (Proxy :: Proxy PixiProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir PixiProjectType f]

  it' "pixi.toml alone is not a Pixi root (discovery triggers on pixi.lock)" $
    withTempDir "roots-python-pixi-toml" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "pixi.toml")
      roots <- projectRoots (Proxy :: Proxy PixiProject) tmpDir [f]
      roots `shouldBe'` []

  it' "uv.lock yields a Uv root" $
    withTempDir "roots-python-uv" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "uv.lock")
      roots <- projectRoots (Proxy :: Proxy UvProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir UvProjectType f]

  it' "a directory with no Uv manifest yields no roots" $
    withTempDir "roots-python-uv-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy UvProject) tmpDir [f]
      roots `shouldBe'` []

  it' "pyproject.toml yields a Poetry root" $
    withTempDir "roots-python-poetry" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "pyproject.toml")
      roots <- projectRoots (Proxy :: Proxy PoetryProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir PoetryProjectType f]

  it' "pyproject.toml yields a Pdm root" $
    withTempDir "roots-python-pdm" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "pyproject.toml")
      roots <- projectRoots (Proxy :: Proxy PdmProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir PdmProjectType f]

  it' "a directory with no pyproject.toml yields no Poetry or Pdm roots" $
    withTempDir "roots-python-poetry-pdm-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      poetryRoots <- projectRoots (Proxy :: Proxy PoetryProject) tmpDir [f]
      poetryRoots `shouldBe'` []
      pdmRoots <- projectRoots (Proxy :: Proxy PdmProject) tmpDir [f]
      pdmRoots `shouldBe'` []
