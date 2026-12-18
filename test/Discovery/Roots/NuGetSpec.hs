{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.NuGetSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Discovery.Roots.RootsUtil (mkMarker)
import Path (mkRelFile)
import Strategy.NuGet (NuGetProject)
import Test.Effect
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (NuGetProjectType))

spec :: Spec
spec = describe "Discovery.Roots.NuGet" $ do
  it' "a .csproj file yields a NuGet root" $
    withTempDir "roots-nuget" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "foo.csproj")
      roots <- projectRoots (Proxy :: Proxy NuGetProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir NuGetProjectType f]

  it' "a .fsproj file yields a NuGet root" $
    withTempDir "roots-nuget-fsproj" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "foo.fsproj")
      roots <- projectRoots (Proxy :: Proxy NuGetProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir NuGetProjectType f]

  it' "a .sln alongside project files does not change the root (the marker stays the project file)" $
    withTempDir "roots-nuget-sln" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "foo.csproj")
      s <- sendIO $ mkMarker tmpDir $(mkRelFile "bar.sln")
      roots <- projectRoots (Proxy :: Proxy NuGetProject) tmpDir [f, s]
      roots `shouldBe'` [ProjectRoot tmpDir NuGetProjectType f]

  it' ".sln alone (no project file) is a root marked by itself" $
    withTempDir "roots-nuget-sln-alone" $ \tmpDir -> do
      s <- sendIO $ mkMarker tmpDir $(mkRelFile "bar.sln")
      roots <- projectRoots (Proxy :: Proxy NuGetProject) tmpDir [s]
      roots `shouldBe'` [ProjectRoot tmpDir NuGetProjectType s]

  it' "the marker is the first project file in suffix preference order" $
    withTempDir "roots-nuget-preference" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "foo.csproj")
      g <- sendIO $ mkMarker tmpDir $(mkRelFile "bar.xproj")
      roots <- projectRoots (Proxy :: Proxy NuGetProject) tmpDir [f, g]
      roots `shouldBe'` [ProjectRoot tmpDir NuGetProjectType f]

  it' "a directory with no project file or .sln yields no roots" $
    withTempDir "roots-nuget-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy NuGetProject) tmpDir [f]
      roots `shouldBe'` []
