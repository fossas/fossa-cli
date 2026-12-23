module Cargo.CargoLockSpec (
  spec,
) where

import Data.List (find)
import Data.Text (Text)
import Data.Text.IO qualified as TIO
import Strategy.Cargo.Lock
import Test.Hspec
import Test.Hspec qualified as H

spec :: H.Spec
spec = do
  v3 <- H.runIO (TIO.readFile "test/Cargo/testdata/cargo_lock_v3.toml")
  v4 <- H.runIO (TIO.readFile "test/Cargo/testdata/cargo_lock_v4.toml")

  v3Spec v3
  v4Spec v4
  legacySpec
  depStringSpec
  errorSpec
  newerVersionSpec

-- | Registry source shared by the fixtures.
registrySource :: Text
registrySource = "registry+https://github.com/rust-lang/crates.io-index"

sparseSource :: Text
sparseSource = "sparse+https://index.crates.io/"

gitDepSourceV3 :: Text
gitDepSourceV3 = "git+https://github.com/example/git_dep?tag=v0.5.0#7e0838891c303123082d623f9d0a5a3b05b0e9c8"

gitDepASource :: Text
gitDepASource = "git+https://github.com/example/git_dep_a?tag=v1.0.0#abc123def456789012345678901234567890abcd"

gitDepBSource :: Text
gitDepBSource = "git+https://github.com/example/git_dep_b#def456abc7890123456789012345678901234abcd"

mkDep :: Text -> Maybe Text -> Maybe Text -> CargoDependency
mkDep = CargoDependency

mkPkg :: Text -> Maybe Text -> Maybe Text -> Maybe Text -> [CargoDependency] -> CargoPackage
mkPkg name version source checksum deps =
  CargoPackage
    { packageName = name
    , packageVersion = version
    , packageSource = source
    , packageChecksum = checksum
    , packageDependencies = deps
    }

-- | Full expected structure of testdata/cargo_lock_v3.toml.
expectedV3 :: CargoLock
expectedV3 =
  CargoLock
    { lockVersion = 3
    , lockWarnings = []
    , lockPackages =
        [ mkPkg
            "my_project"
            (Just "0.1.0")
            Nothing
            Nothing
            [ mkDep "clap" (Just "2.33.0") Nothing
            , mkDep "my_local_lib" Nothing Nothing
            ]
        , mkPkg
            "clap"
            (Just "2.33.0")
            (Just registrySource)
            (Just "b1f5388f38ba8b63a4c1c94a0f11945f67330b630664e38827200af0852c104a")
            [ mkDep "ansi_term" (Just "0.11.0") Nothing
            , mkDep "winapi" (Just "0.3.8") Nothing
            ]
        , mkPkg
            "winapi"
            (Just "0.3.8")
            (Just sparseSource)
            (Just "10429ff5b272cb971f0d6376d2aa6691cb76d6cd1601980bd2893f432c117bc0")
            []
        , mkPkg "git_dep" (Just "0.5.0") (Just gitDepSourceV3) Nothing []
        , mkPkg
            "my_local_lib"
            (Just "0.1.0")
            Nothing
            Nothing
            [mkDep "clap" (Just "2.33.0") Nothing]
        ]
    }

-- | Full expected structure of testdata/cargo_lock_v4.toml.
expectedV4 :: CargoLock
expectedV4 =
  CargoLock
    { lockVersion = 4
    , lockWarnings = []
    , lockPackages =
        [ mkPkg
            "my_project"
            (Just "0.1.0")
            Nothing
            Nothing
            [ mkDep "clap" (Just "2.33.0") Nothing
            , mkDep "git_dep_a" Nothing Nothing
            , mkDep "git_dep_b" Nothing Nothing
            ]
        , mkPkg
            "clap"
            (Just "2.33.0")
            (Just registrySource)
            (Just "b1f5388f38ba8b63a4c1c94a0f11945f67330b630664e38827200af0852c104a")
            [mkDep "ansi_term" (Just "0.12.1") Nothing]
        , mkPkg
            "ansi_term"
            (Just "0.12.1")
            (Just registrySource)
            (Just "5079b84978794566068f994c4061d92d0f3e33f98475a0681a9b8a7d2e99c99d")
            []
        , mkPkg "git_dep_a" (Just "1.0.0") (Just gitDepASource) Nothing []
        , mkPkg "git_dep_b" Nothing (Just gitDepBSource) Nothing []
        ]
    }

v3Spec :: Text -> Spec
v3Spec contents = do
  let result = parseCargoLock contents
  describe "parseCargoLock (v3 fixture)" $ do
    it "should parse into the expected structure" $
      result `shouldBe` Right expectedV3

    it "should have no warnings for a supported version" $
      case result of
        Right lock -> lockWarnings lock `shouldBe` []
        Left err -> expectationFailure $ "unexpected error: " <> show err

    it "should mark local packages as having no source" $
      case lookupPkg result "my_local_lib" of
        Just pkg -> packageSource pkg `shouldBe` Nothing
        Nothing -> expectationFailure "my_local_lib not found"

    it "should give local packages no checksum" $
      case lookupPkg result "my_local_lib" of
        Just pkg -> packageChecksum pkg `shouldBe` Nothing
        Nothing -> expectationFailure "my_local_lib not found"

    it "should default missing dependencies arrays to empty" $
      case lookupPkg result "winapi" of
        Just pkg -> packageDependencies pkg `shouldBe` []
        Nothing -> expectationFailure "winapi not found"

    it "should parse git sources verbatim" $
      case lookupPkg result "git_dep" of
        Just pkg -> packageSource pkg `shouldBe` Just gitDepSourceV3
        Nothing -> expectationFailure "git_dep not found"

v4Spec :: Text -> Spec
v4Spec contents = do
  let result = parseCargoLock contents
  describe "parseCargoLock (v4 fixture)" $ do
    it "should parse into the expected structure" $
      result `shouldBe` Right expectedV4

    it "should keep unversioned git packages at version Nothing" $
      case lookupPkg result "git_dep_b" of
        Just pkg -> packageVersion pkg `shouldBe` Nothing
        Nothing -> expectationFailure "git_dep_b not found"

    it "should keep versioned git packages at their version" $
      case lookupPkg result "git_dep_a" of
        Just pkg -> packageVersion pkg `shouldBe` Just "1.0.0"
        Nothing -> expectationFailure "git_dep_a not found"

    it "should surface no warnings" $
      case result of
        Right lock -> lockWarnings lock `shouldBe` []
        Left err -> expectationFailure $ "unexpected error: " <> show err

depStringSpec :: Spec
depStringSpec =
  describe "parseDependencyString" $ do
    it "should parse a bare name" $
      parseDependencyString "ansi_term"
        `shouldBe` CargoDependency "ansi_term" Nothing Nothing

    it "should parse a disambiguated name + version" $
      parseDependencyString "ansi_term 0.12.1"
        `shouldBe` CargoDependency "ansi_term" (Just "0.12.1") Nothing

    it "should split on the last space when there is more than one" $
      parseDependencyString "my dep 1.0.0"
        `shouldBe` CargoDependency "my dep" (Just "1.0.0") Nothing

    it "should keep a trailing parenthesized source suffix" $
      parseDependencyString "foo 1.2.3 (git+https://example.com/repo#abc1234)"
        `shouldBe` CargoDependency "foo" (Just "1.2.3") (Just "git+https://example.com/repo#abc1234")

    it "should keep a registry source suffix" $
      parseDependencyString "bar 0.1.0 (registry+https://github.com/rust-lang/crates.io-index)"
        `shouldBe` CargoDependency "bar" (Just "0.1.0") (Just registrySource)

    it "should treat a lone closing parenthesis as no suffix" $
      parseDependencyString "foo)"
        `shouldBe` CargoDependency "foo)" Nothing Nothing

    it "should treat an unclosed suffix as no suffix" $
      parseDependencyString "foo 1.0.0 ("
        `shouldBe` CargoDependency "foo 1.0.0" (Just "(") Nothing

    it "should treat a missing closing parenthesis as no suffix" $
      parseDependencyString "foo 1.0.0 (reg"
        `shouldBe` CargoDependency "foo 1.0.0" (Just "(reg") Nothing

errorSpec :: Spec
errorSpec = do
  describe "parseCargoLock errors" $ do
    let malformed = "version = 3\n\n[[package]]\nname = "
        metadataNotATable = "metadata = 3\n\n[[package]]\nname = \"x\"\nversion = \"1.0.0\"\n"

    it "should surface malformed TOML as a parse error" $
      parseCargoLock malformed `shouldSatisfy` isTomlParseError

    it "should surface a non-table [metadata] as a parse error" $
      parseCargoLock metadataNotATable `shouldSatisfy` isTomlParseError

    it "should reject TOML with neither [[package]] nor [root]" $ do
      parseCargoLock "version = 3\n" `shouldSatisfy` isTomlParseError
      parseCargoLock "" `shouldSatisfy` isTomlParseError

newerVersionSpec :: Spec
newerVersionSpec = do
  let v9 =
        "version = 9\n\n[[package]]\n"
          <> "name = \"my_project\"\n"
          <> "version = \"0.1.0\"\n"
          <> "dependencies = [\"clap 2.33.0\"]\n"
  describe "parseCargoLock (version > 4)" $ do
    it "should parse a v9 lockfile successfully" $
      parseCargoLock v9
        `shouldSatisfy` \case
          Right lock -> lockVersion lock == 9
          Left _ -> False

    it "should surface a warning for a newer-than-known version" $
      case parseCargoLock v9 of
        Right lock ->
          lockWarnings lock
            `shouldBe` ["Cargo.lock version 9 is newer than the latest known lockfile version (4); parsed on a best-effort basis."]
        Left err -> expectationFailure $ "unexpected error: " <> show err

-- ===========================================================================
-- Legacy lockfile layouts (no top-level version key)

-- | A v1 lockfile: no top-level "version" key, checksums in [metadata].
legacyV1Lock :: Text
legacyV1Lock =
  "[[package]]\n"
    <> "name = \"my_project\"\n"
    <> "version = \"0.1.0\"\n"
    <> "dependencies = [\n"
    <> " \"bar 0.1.0 (registry+https://github.com/rust-lang/crates.io-index)\",\n"
    <> "]\n"
    <> "\n[[package]]\n"
    <> "name = \"bar\"\n"
    <> "version = \"0.1.0\"\n"
    <> "source = \"registry+https://github.com/rust-lang/crates.io-index\"\n"
    <> "\n[metadata]\n"
    <> "\"checksum bar 0.1.0 (registry+https://github.com/rust-lang/crates.io-index)\" = \"b1f5388f38ba8b63a4c1c94a0f11945f67330b630664e38827200af0852c104a\"\n"

-- | A v2 lockfile: no top-level "version" key or [metadata], inline checksums.
legacyV2Lock :: Text
legacyV2Lock =
  "[[package]]\n"
    <> "name = \"my_project\"\n"
    <> "version = \"0.1.0\"\n"
    <> "dependencies = [\"bar\"]\n"
    <> "\n[[package]]\n"
    <> "name = \"bar\"\n"
    <> "version = \"0.1.0\"\n"
    <> "source = \"registry+https://github.com/rust-lang/crates.io-index\"\n"
    <> "checksum = \"b1f5388f38ba8b63a4c1c94a0f11945f67330b630664e38827200af0852c104a\"\n"

-- | The oldest layout: the workspace root package lives in a [root] table.
-- No [metadata] table, so Cargo's detection calls it v2.
legacyRootLock :: Text
legacyRootLock =
  "[root]\n"
    <> "name = \"my_project\"\n"
    <> "version = \"0.1.0\"\n"
    <> "dependencies = [\n"
    <> " \"bar 0.1.0 (registry+https://github.com/rust-lang/crates.io-index)\",\n"
    <> "]\n"
    <> "\n[[package]]\n"
    <> "name = \"bar\"\n"
    <> "version = \"0.1.0\"\n"
    <> "source = \"registry+https://github.com/rust-lang/crates.io-index\"\n"

-- | A [root]-only lockfile: no [[package]] list at all.
legacyRootOnlyLock :: Text
legacyRootOnlyLock =
  "[root]\n"
    <> "name = \"my_project\"\n"
    <> "version = \"0.1.0\"\n"
    <> "dependencies = [\"bar 0.1.0 (registry+https://github.com/rust-lang/crates.io-index)\"]\n"

legacySpec :: Spec
legacySpec = do
  describe "parseCargoLock (legacy v1 lockfile)" $ do
    let result = parseCargoLock legacyV1Lock

    it "should detect version 1 from the [metadata] checksum keys" $
      case result of
        Right lock -> lockVersion lock `shouldBe` 1
        Left err -> expectationFailure $ "unexpected error: " <> show err

    it "should parse the full name-version-source dependency string" $
      case lookupPkg result "my_project" of
        Just pkg -> packageDependencies pkg `shouldBe` [mkDep "bar" (Just "0.1.0") (Just registrySource)]
        Nothing -> expectationFailure "my_project not found"

    it "should keep v1 packages checksum-less (checksums live in [metadata])" $
      case lookupPkg result "bar" of
        Just pkg -> packageChecksum pkg `shouldBe` Nothing
        Nothing -> expectationFailure "bar not found"

    it "should surface no warnings for a legacy v1 lockfile" $
      case result of
        Right lock -> lockWarnings lock `shouldBe` []
        Left err -> expectationFailure $ "unexpected error: " <> show err

  describe "parseCargoLock (legacy v2 lockfile)" $ do
    let result = parseCargoLock legacyV2Lock

    it "should detect version 2 when [metadata] has no checksum keys" $
      case result of
        Right lock -> lockVersion lock `shouldBe` 2
        Left err -> expectationFailure $ "unexpected error: " <> show err

    it "should parse a compact dependency string without a version" $
      case lookupPkg result "my_project" of
        Just pkg -> packageDependencies pkg `shouldBe` [mkDep "bar" Nothing Nothing]
        Nothing -> expectationFailure "my_project not found"

    it "should keep the inline checksum of a v2 package" $
      case lookupPkg result "bar" of
        Just pkg -> packageChecksum pkg `shouldBe` Just "b1f5388f38ba8b63a4c1c94a0f11945f67330b630664e38827200af0852c104a"
        Nothing -> expectationFailure "bar not found"

    it "should surface no warnings for a legacy v2 lockfile" $
      case result of
        Right lock -> lockWarnings lock `shouldBe` []
        Left err -> expectationFailure $ "unexpected error: " <> show err

  describe "parseCargoLock ([root]-only layout)" $ do
    let result = parseCargoLock legacyRootOnlyLock

    it "should parse with the root package present and no [[package]] list" $
      case result of
        Right lock -> do
          lockVersion lock `shouldBe` 2
          map packageName (lockPackages lock) `shouldBe` ["my_project"]
        Left err -> expectationFailure $ "unexpected error: " <> show err

    it "should parse the root package's dependency string" $
      case lookupPkg result "my_project" of
        Just pkg -> packageDependencies pkg `shouldBe` [mkDep "bar" (Just "0.1.0") (Just registrySource)]
        Nothing -> expectationFailure "my_project not found"

    it "should surface no warnings for a [root]-only lockfile" $
      case result of
        Right lock -> lockWarnings lock `shouldBe` []
        Left err -> expectationFailure $ "unexpected error: " <> show err

  describe "parseCargoLock (oldest [root] layout)" $ do
    let result = parseCargoLock legacyRootLock

    it "should detect version 2 (Cargo's detection ignores [root])" $
      case result of
        Right lock -> lockVersion lock `shouldBe` 2
        Left err -> expectationFailure $ "unexpected error: " <> show err

    it "should include the [root] package alongside the dependencies" $
      case result of
        Right lock -> map packageName (lockPackages lock) `shouldBe` ["bar", "my_project"]
        Left err -> expectationFailure $ "unexpected error: " <> show err

    it "should parse the [root] package's source-suffixed dependency string" $
      case lookupPkg result "my_project" of
        Just pkg -> packageDependencies pkg `shouldBe` [mkDep "bar" (Just "0.1.0") (Just registrySource)]
        Nothing -> expectationFailure "my_project not found"

    it "should surface no warnings for a [root] layout lockfile" $
      case result of
        Right lock -> lockWarnings lock `shouldBe` []
        Left err -> expectationFailure $ "unexpected error: " <> show err

  describe "parseCargoLock (explicit legacy versions)" $ do
    it "should accept an explicit version 1" $
      parseCargoLock "version = 1\n\n[[package]]\nname = \"x\"\nversion = \"1.0.0\"\n"
        `shouldSatisfy` \case
          Right lock -> lockVersion lock == 1 && null (lockWarnings lock)
          Left _ -> False

    it "should accept an explicit version 2" $
      parseCargoLock "version = 2\n\n[[package]]\nname = \"x\"\nversion = \"1.0.0\"\n"
        `shouldSatisfy` \case
          Right lock -> lockVersion lock == 2 && null (lockWarnings lock)
          Left _ -> False

lookupPkg :: Either CargoLockError CargoLock -> Text -> Maybe CargoPackage
lookupPkg (Right lock) name = find (\p -> packageName p == name) (lockPackages lock)
lookupPkg (Left _) _ = Nothing

isTomlParseError :: Either CargoLockError CargoLock -> Bool
isTomlParseError (Left (TomlParseError _)) = True
isTomlParseError _ = False
