{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.JvmSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Discovery.Roots.RootsUtil (mkMarker)
import Path (mkRelFile)
import Strategy.Leiningen (LeiningenProject)
import Strategy.Maven (MavenProject)
import Strategy.Scala (ScalaProject)
import Test.Effect
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (LeiningenProjectType, MavenProjectType, ScalaProjectType))

spec :: Spec
spec = describe "Discovery.Roots.Jvm" $ do
  it' "pom.xml yields a Maven root" $
    withTempDir "roots-jvm-maven" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "pom.xml")
      roots <- projectRoots (Proxy :: Proxy MavenProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir MavenProjectType f]

  it' "a directory with no pom.xml yields no Maven roots" $
    withTempDir "roots-jvm-maven-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy MavenProject) tmpDir [f]
      roots `shouldBe'` []

  it' "a *.pom file yields a Maven root marked by the .pom file" $
    withTempDir "roots-jvm-maven-pom-suffix" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "library.pom")
      roots <- projectRoots (Proxy :: Proxy MavenProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir MavenProjectType f]

  it' "pom.xml is preferred over a *.pom file as the marker" $
    withTempDir "roots-jvm-maven-preference" $ \tmpDir -> do
      p <- sendIO $ mkMarker tmpDir $(mkRelFile "pom.xml")
      l <- sendIO $ mkMarker tmpDir $(mkRelFile "library.pom")
      roots <- projectRoots (Proxy :: Proxy MavenProject) tmpDir [p, l]
      roots `shouldBe'` [ProjectRoot tmpDir MavenProjectType p]

  it' "build.sbt yields a Scala root" $
    withTempDir "roots-jvm-scala" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "build.sbt")
      roots <- projectRoots (Proxy :: Proxy ScalaProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir ScalaProjectType f]

  it' "a directory with no build.sbt yields no Scala roots" $
    withTempDir "roots-jvm-scala-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy ScalaProject) tmpDir [f]
      roots `shouldBe'` []

  it' "project.clj yields a Leiningen root" $
    withTempDir "roots-jvm-leiningen" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "project.clj")
      roots <- projectRoots (Proxy :: Proxy LeiningenProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir LeiningenProjectType f]

  it' "a directory with no project.clj yields no Leiningen roots" $
    withTempDir "roots-jvm-leiningen-none" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "README.md")
      roots <- projectRoots (Proxy :: Proxy LeiningenProject) tmpDir [f]
      roots `shouldBe'` []
