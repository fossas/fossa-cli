{-# LANGUAGE TemplateHaskell #-}

module Discovery.Roots.JvmSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Discovery.Roots.RootsUtil (mkFile, mkMarker)
import Path (mkRelFile, (</>))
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

  it' "an aggregator pom.xml (<modules>) is a root like any other pom — detection reads no content" $
    withTempDir "roots-jvm-maven-modules" $ \tmpDir -> do
      f <- sendIO $ mkFile tmpDir $(mkRelFile "pom.xml") "<project><modules><module>lib</module></modules></project>"
      roots <- projectRoots (Proxy :: Proxy MavenProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir MavenProjectType f]

  it' "an empty <modules> element is still just a pom.xml root (the filename is the signal)" $
    withTempDir "roots-jvm-maven-modules-empty" $ \tmpDir -> do
      f <- sendIO $ mkFile tmpDir $(mkRelFile "pom.xml") "<project><modules></modules></project>"
      roots <- projectRoots (Proxy :: Proxy MavenProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir MavenProjectType f]

  it' "a pom.xml without <modules> yields a Maven root" $
    withTempDir "roots-jvm-maven-no-modules" $ \tmpDir -> do
      f <- sendIO $ mkFile tmpDir $(mkRelFile "pom.xml") "<project><artifactId>lib</artifactId></project>"
      roots <- projectRoots (Proxy :: Proxy MavenProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir MavenProjectType f]

  it' "unparseable XML still yields a root (detection reads no content)" $
    withTempDir "roots-jvm-maven-bad-xml" $ \tmpDir -> do
      f <- sendIO $ mkFile tmpDir $(mkRelFile "pom.xml") "not xml at all"
      roots <- projectRoots (Proxy :: Proxy MavenProject) tmpDir [f]
      roots `shouldBe'` [ProjectRoot tmpDir MavenProjectType f]

  it' "an unreadable pom.xml still yields a root (detection is filename-only)" $
    withTempDir "roots-jvm-maven-missing" $ \tmpDir -> do
      -- The listing names a pom that is not on disk (a file that vanished
      -- after listing, a dangling symlink): detection is a filename check,
      -- so the root is claimed rather than skipped.
      let missing = tmpDir </> $(mkRelFile "pom.xml")
      roots <- projectRoots (Proxy :: Proxy MavenProject) tmpDir [missing]
      roots `shouldBe'` [ProjectRoot tmpDir MavenProjectType missing]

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
