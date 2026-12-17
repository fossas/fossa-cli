{-# LANGUAGE TemplateHaskell #-}

module Discovery.RootsSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.ByteString qualified as BS
import Data.Proxy (Proxy (..))
import Discovery.Roots
import Path (Abs, Dir, File, Path, Rel, mkRelDir, mkRelFile, parent, toFilePath, (</>))
import Path.IO (createDirIfMissing)
import Strategy.Gradle (GradleProject)
import Test.Effect
import Test.Hspec (Spec, describe)

-- | Stand-in single-manifest strategy, to exercise the defaulted 'projectRoots'.
data FakeCrate = FakeCrate deriving (Eq, Ord, Show)

instance HasRootIdentity FakeCrate where
  rootStrategyId _ = "fake"
  rootManifestPrefixes _ = ["fake.crate"]

instance HasProjectRoots FakeCrate

-- | Create an (empty) marker file, making parent directories as needed.
mkMarker :: Path Abs Dir -> Path Rel File -> IO (Path Abs File)
mkMarker base rel = do
  let f = base </> rel
  createDirIfMissing True (parent f)
  BS.writeFile (toFilePath f) ""
  pure f

spec :: Spec
spec = describe "Discovery.Roots" $ do
  it' "settings.gradle alone yields one non-orphan root" $
    withTempDir "roots-settings-only" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "settings.gradle")
      projectRoots (Proxy :: Proxy GradleProject) tmpDir [] [f] `shouldBe'` [ProjectRoot tmpDir "gradle" f False]

  it' "settings.gradle.kts yields one root (the .kts prefix match)" $
    withTempDir "roots-settings-kts" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "settings.gradle.kts")
      projectRoots (Proxy :: Proxy GradleProject) tmpDir [] [f] `shouldBe'` [ProjectRoot tmpDir "gradle" f False]

  it' "build.gradle without any settings anywhere is an orphan root" $
    withTempDir "roots-orphan-build" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "build.gradle")
      projectRoots (Proxy :: Proxy GradleProject) tmpDir [] [f] `shouldBe'` [ProjectRoot tmpDir "gradle" f True]

  it' "nested build.gradle dirs under a settings root are not roots" $
    withTempDir "roots-multimodule" $ \tmpDir -> do
      s <- sendIO $ mkMarker tmpDir $(mkRelFile "settings.gradle")
      b1 <- sendIO $ mkMarker tmpDir $(mkRelFile "sub/a/build.gradle")
      b2 <- sendIO $ mkMarker tmpDir $(mkRelFile "sub/b/build.gradle")
      b3 <- sendIO $ mkMarker tmpDir $(mkRelFile "sub/c/build.gradle")
      projectRoots (Proxy :: Proxy GradleProject) tmpDir [] [s, b1, b2, b3] `shouldBe'` [ProjectRoot tmpDir "gradle" s False]

  it' "two sibling roots each with their own settings.gradle yield two roots" $
    withTempDir "roots-siblings" $ \tmpDir -> do
      s1 <- sendIO $ mkMarker tmpDir $(mkRelFile "one/settings.gradle")
      s2 <- sendIO $ mkMarker tmpDir $(mkRelFile "two/settings.gradle")
      b2 <- sendIO $ mkMarker tmpDir $(mkRelFile "two/sub/build.gradle")
      projectRoots (Proxy :: Proxy GradleProject) tmpDir [] [s1, s2, b2]
        `shouldBe'` [ ProjectRoot (tmpDir </> $(mkRelDir "one")) "gradle" s1 False
                   , ProjectRoot (tmpDir </> $(mkRelDir "two")) "gradle" s2 False
                   ]

  it' "the GradleProject instance override produces the expected root" $
    withTempDir "roots-gradle-instance" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "settings.gradle")
      projectRoots (Proxy :: Proxy GradleProject) tmpDir [] [f] `shouldBe'` [ProjectRoot tmpDir "gradle" f False]

  it' "the defaulted projectRoots makes roots equal to manifest dirs" $
    withTempDir "roots-default-member" $ \tmpDir -> do
      f <- sendIO $ mkMarker tmpDir $(mkRelFile "pkg/fake.crate")
      g <- sendIO $ mkMarker tmpDir $(mkRelFile "other/readme.txt")
      projectRoots (Proxy :: Proxy FakeCrate) tmpDir [] [f, g] `shouldBe'` [ProjectRoot (tmpDir </> $(mkRelDir "pkg")) "fake" f False]