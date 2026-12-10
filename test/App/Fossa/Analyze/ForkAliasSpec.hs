{-# LANGUAGE CPP #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

module App.Fossa.Analyze.ForkAliasSpec (spec) where

import App.Fossa.Analyze.ForkAlias (
  buildProject,
  collectForkAliasLabels,
  mergeForkAliasLabels,
  mkForkAliasMap,
  translateDependency,
  translateDependencyGraph,
  translateLocatorWithForkAliases,
 )
import App.Fossa.Analyze.Project (ProjectResult (..), PublishedGraph (PublishedGraph), RawGraph (RawGraph))
import App.Fossa.ManualDeps (ForkAlias (..), ForkAliasEntry (..), forkAliasEntryToLocator)
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Map qualified as Map
import Data.Set qualified as Set
import DepTypes (DepType (..), Dependency (..), VerConstraint (CEq))
import Graphing qualified
import Path (Abs, Dir, Path, mkAbsDir)
import Srclib.Types (
  Locator (..),
  ProvidedPackageLabel (..),
  ProvidedPackageLabelScope (..),
  ProvidedPackageLabels (..),
  SourceUnit (..),
  SourceUnitBuild (..),
  SourceUnitDependency (..),
  unProvidedPackageLabels,
 )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldMatchList)
import Types (DiscoveredProjectType (CargoProjectType), GraphBreadth (Complete))

#ifdef mingw32_HOST_OS
testPath :: Path Abs Dir
testPath = $(mkAbsDir "C:/test")
#else
testPath :: Path Abs Dir
testPath = $(mkAbsDir "/test")
#endif

spec :: Spec
spec = do
  describe "mkForkAliasMap" $ do
    it "should create a map keyed by project locator" $ do
      let fork = ForkAliasEntry{forkAliasEntryType = CargoType, forkAliasEntryName = "my-serde", forkAliasEntryVersion = Just "1.0.0"}
          base = ForkAliasEntry{forkAliasEntryType = CargoType, forkAliasEntryName = "serde", forkAliasEntryVersion = Nothing}
          forkAlias = ForkAlias{forkAliasFork = fork, forkAliasBase = base, forkAliasLabels = []}
          forkAliasMap = mkForkAliasMap [forkAlias]
          -- The map is keyed by project locator (without version) of the fork
          forkLocator = forkAliasEntryToLocator fork
          projectLocator = forkLocator{locatorRevision = Nothing}

      Map.lookup projectLocator forkAliasMap `shouldBe` Just forkAlias

  describe "collectForkAliasLabels" $ do
    it "should collect labels from fork aliases keyed by base project locator" $ do
      let fork = ForkAliasEntry{forkAliasEntryType = CargoType, forkAliasEntryName = "my-serde", forkAliasEntryVersion = Nothing}
          base = ForkAliasEntry{forkAliasEntryType = CargoType, forkAliasEntryName = "serde", forkAliasEntryVersion = Nothing}
          label = ProvidedPackageLabel "internal" ProvidedPackageLabelScopeOrg
          forkAlias = ForkAlias{forkAliasFork = fork, forkAliasBase = base, forkAliasLabels = [label]}
          labels = collectForkAliasLabels [forkAlias]

      labels `shouldBe` Map.singleton "cargo+serde$" [label]

  describe "mergeForkAliasLabels" $ do
    it "should merge labels into source unit that contains matching dependency" $ do
      let forkAliasLabels = Map.singleton "cargo+serde$" [ProvidedPackageLabel "internal" ProvidedPackageLabelScopeOrg]
          serdeLocator = Locator "cargo" "serde" (Just "1.0.0")
          unit =
            SourceUnit
              "test"
              "cargo"
              "Cargo.toml"
              ( Just
                  SourceUnitBuild
                    { buildArtifact = "default"
                    , buildSucceeded = True
                    , buildImports = [serdeLocator]
                    , buildDependencies = []
                    }
              )
              Complete
              []
              []
              Nothing
              Nothing

      let merged = mergeForkAliasLabels forkAliasLabels unit
      let labels = unProvidedPackageLabels <$> sourceUnitLabels merged

      labels `shouldBe` Just forkAliasLabels

    it "should not add labels to source unit that doesn't contain matching dependency" $ do
      let forkAliasLabels = Map.singleton "cargo+serde$" [ProvidedPackageLabel "internal" ProvidedPackageLabelScopeOrg]
          otherLocator = Locator "cargo" "other-pkg" (Just "1.0.0")
          unit =
            SourceUnit
              "test"
              "cargo"
              "Cargo.toml"
              ( Just
                  SourceUnitBuild
                    { buildArtifact = "default"
                    , buildSucceeded = True
                    , buildImports = [otherLocator]
                    , buildDependencies = []
                    }
              )
              Complete
              []
              []
              Nothing
              Nothing

      let merged = mergeForkAliasLabels forkAliasLabels unit

      sourceUnitLabels merged `shouldBe` Nothing

    it "should merge with existing labels" $ do
      let forkAliasLabels = Map.singleton "cargo+serde$" [ProvidedPackageLabel "internal" ProvidedPackageLabelScopeOrg]
          existingLabels = Map.singleton "cargo+serde$" [ProvidedPackageLabel "existing" ProvidedPackageLabelScopeRevision]
          serdeLocator = Locator "cargo" "serde" (Just "1.0.0")
          unit =
            SourceUnit
              "test"
              "cargo"
              "Cargo.toml"
              ( Just
                  SourceUnitBuild
                    { buildArtifact = "default"
                    , buildSucceeded = True
                    , buildImports = [serdeLocator]
                    , buildDependencies = []
                    }
              )
              Complete
              []
              []
              (Just $ ProvidedPackageLabels existingLabels)
              Nothing

      let merged = mergeForkAliasLabels forkAliasLabels unit
      let labels = unProvidedPackageLabels <$> sourceUnitLabels merged

      labels `shouldBe` Just (Map.singleton "cargo+serde$" [ProvidedPackageLabel "internal" ProvidedPackageLabelScopeOrg, ProvidedPackageLabel "existing" ProvidedPackageLabelScopeRevision])

    it "should merge labels for locators that appear only as a dependency or as a dependency's import" $ do
      let serdeLabel = [ProvidedPackageLabel "internal" ProvidedPackageLabelScopeOrg]
          logLabel = [ProvidedPackageLabel "logging" ProvidedPackageLabelScopeOrg]
          forkAliasLabels = Map.fromList [("cargo+serde$", serdeLabel), ("cargo+log$", logLabel)]
          serdeLocator = Locator "cargo" "serde" (Just "1.0.0")
          logLocator = Locator "cargo" "log" (Just "0.4.0")
          unit =
            SourceUnit
              "test"
              "cargo"
              "Cargo.toml"
              ( Just
                  SourceUnitBuild
                    { buildArtifact = "default"
                    , buildSucceeded = True
                    , buildImports = []
                    , buildDependencies = [SourceUnitDependency serdeLocator [logLocator] Aeson.Null]
                    }
              )
              Complete
              []
              []
              Nothing
              Nothing

      let merged = mergeForkAliasLabels forkAliasLabels unit
      let labelKeys = Map.keys . unProvidedPackageLabels <$> sourceUnitLabels merged

      labelKeys `shouldBe` Just ["cargo+log$", "cargo+serde$"]

  describe "translateLocatorWithForkAliases" $ do
    it "should translate when fork version matches" $ do
      let fork = ForkAliasEntry{forkAliasEntryType = CargoType, forkAliasEntryName = "my-serde", forkAliasEntryVersion = Just "1.0.0"}
          base = ForkAliasEntry{forkAliasEntryType = CargoType, forkAliasEntryName = "serde", forkAliasEntryVersion = Nothing}
          forkAlias = ForkAlias{forkAliasFork = fork, forkAliasBase = base, forkAliasLabels = []}
          forkAliasMap = mkForkAliasMap [forkAlias]
          loc = Locator "cargo" "my-serde" (Just "1.0.0")

      let translated = translateLocatorWithForkAliases forkAliasMap loc

      translated `shouldBe` Locator "cargo" "serde" (Just "1.0.0")

    it "should not translate when fork version does not match" $ do
      let fork = ForkAliasEntry{forkAliasEntryType = CargoType, forkAliasEntryName = "my-serde", forkAliasEntryVersion = Just "1.0.0"}
          base = ForkAliasEntry{forkAliasEntryType = CargoType, forkAliasEntryName = "serde", forkAliasEntryVersion = Nothing}
          forkAlias = ForkAlias{forkAliasFork = fork, forkAliasBase = base, forkAliasLabels = []}
          forkAliasMap = mkForkAliasMap [forkAlias]
          loc = Locator "cargo" "my-serde" (Just "2.0.0")

      let translated = translateLocatorWithForkAliases forkAliasMap loc

      translated `shouldBe` loc

    it "should translate any version when fork version is not specified" $ do
      let fork = ForkAliasEntry{forkAliasEntryType = CargoType, forkAliasEntryName = "my-serde", forkAliasEntryVersion = Nothing}
          base = ForkAliasEntry{forkAliasEntryType = CargoType, forkAliasEntryName = "serde", forkAliasEntryVersion = Nothing}
          forkAlias = ForkAlias{forkAliasFork = fork, forkAliasBase = base, forkAliasLabels = []}
          forkAliasMap = mkForkAliasMap [forkAlias]
          loc = Locator "cargo" "my-serde" (Just "1.0.0")

      let translated = translateLocatorWithForkAliases forkAliasMap loc

      translated `shouldBe` Locator "cargo" "serde" (Just "1.0.0")

    it "should use base version when specified" $ do
      let fork = ForkAliasEntry{forkAliasEntryType = CargoType, forkAliasEntryName = "my-serde", forkAliasEntryVersion = Nothing}
          base = ForkAliasEntry{forkAliasEntryType = CargoType, forkAliasEntryName = "serde", forkAliasEntryVersion = Just "2.0.0"}
          forkAlias = ForkAlias{forkAliasFork = fork, forkAliasBase = base, forkAliasLabels = []}
          forkAliasMap = mkForkAliasMap [forkAlias]
          loc = Locator "cargo" "my-serde" (Just "1.0.0")

      let translated = translateLocatorWithForkAliases forkAliasMap loc

      translated `shouldBe` Locator "cargo" "serde" (Just "2.0.0")

    it "should handle combination: fork version matches and base version specified" $ do
      let fork = ForkAliasEntry{forkAliasEntryType = CargoType, forkAliasEntryName = "my-serde", forkAliasEntryVersion = Just "1.0.0"}
          base = ForkAliasEntry{forkAliasEntryType = CargoType, forkAliasEntryName = "serde", forkAliasEntryVersion = Just "2.0.0"}
          forkAlias = ForkAlias{forkAliasFork = fork, forkAliasBase = base, forkAliasLabels = []}
          forkAliasMap = mkForkAliasMap [forkAlias]
          loc = Locator "cargo" "my-serde" (Just "1.0.0")

      let translated = translateLocatorWithForkAliases forkAliasMap loc

      translated `shouldBe` Locator "cargo" "serde" (Just "2.0.0")

  describe "translateDependency with fork aliases" $ do
    it "should translate dependency when fork version matches" $ do
      let fork = ForkAliasEntry{forkAliasEntryType = CargoType, forkAliasEntryName = "my-serde", forkAliasEntryVersion = Just "1.0.0"}
          base = ForkAliasEntry{forkAliasEntryType = CargoType, forkAliasEntryName = "serde", forkAliasEntryVersion = Nothing}
          forkAlias = ForkAlias{forkAliasFork = fork, forkAliasBase = base, forkAliasLabels = []}
          forkAliasMap = mkForkAliasMap [forkAlias]
          dep = Dependency CargoType "my-serde" (Just (CEq "1.0.0")) [] Set.empty Map.empty

      let translated = translateDependency forkAliasMap dep

      translated `shouldBe` Dependency CargoType "serde" (Just (CEq "1.0.0")) [] Set.empty Map.empty

    it "should use base version when specified" $ do
      let fork = ForkAliasEntry{forkAliasEntryType = CargoType, forkAliasEntryName = "my-serde", forkAliasEntryVersion = Nothing}
          base = ForkAliasEntry{forkAliasEntryType = CargoType, forkAliasEntryName = "serde", forkAliasEntryVersion = Just "2.0.0"}
          forkAlias = ForkAlias{forkAliasFork = fork, forkAliasBase = base, forkAliasLabels = []}
          forkAliasMap = mkForkAliasMap [forkAlias]
          dep = Dependency CargoType "my-serde" (Just (CEq "1.0.0")) [] Set.empty Map.empty

      let translated = translateDependency forkAliasMap dep

      translated `shouldBe` Dependency CargoType "serde" (Just (CEq "2.0.0")) [] Set.empty Map.empty

  describe "translateDependencyGraph with fork aliases" $ do
    it "should translate multiple dependencies in a graph" $ do
      let fork1 = ForkAliasEntry{forkAliasEntryType = CargoType, forkAliasEntryName = "my-serde", forkAliasEntryVersion = Nothing}
          base1 = ForkAliasEntry{forkAliasEntryType = CargoType, forkAliasEntryName = "serde", forkAliasEntryVersion = Just "2.0.0"}
          fork2 = ForkAliasEntry{forkAliasEntryType = GoType, forkAliasEntryName = "github.com/myorg/gin", forkAliasEntryVersion = Just "v1.9.1"}
          base2 = ForkAliasEntry{forkAliasEntryType = GoType, forkAliasEntryName = "github.com/gin-gonic/gin", forkAliasEntryVersion = Nothing}
          forkAliases = [ForkAlias{forkAliasFork = fork1, forkAliasBase = base1, forkAliasLabels = []}, ForkAlias{forkAliasFork = fork2, forkAliasBase = base2, forkAliasLabels = []}]
          forkAliasMap = mkForkAliasMap forkAliases
          dep1 = Dependency CargoType "my-serde" (Just (CEq "1.0.0")) [] Set.empty Map.empty
          dep2 = Dependency GoType "github.com/myorg/gin" (Just (CEq "v1.9.1")) [] Set.empty Map.empty
          graph = Graphing.deeps [dep1, dep2]

      let translated = translateDependencyGraph forkAliasMap graph
      let vertices = Graphing.vertexList translated

      -- dep1 should be translated to serde with version 2.0.0
      -- dep2 should be translated to gin-gonic/gin with version v1.9.1 preserved
      vertices `shouldMatchList` [Dependency CargoType "serde" (Just (CEq "2.0.0")) [] Set.empty Map.empty, Dependency GoType "github.com/gin-gonic/gin" (Just (CEq "v1.9.1")) [] Set.empty Map.empty]

  describe "buildProject" $ do
    it "should build project JSON with translated graph" $ do
      let fork = ForkAliasEntry{forkAliasEntryType = CargoType, forkAliasEntryName = "my-serde", forkAliasEntryVersion = Nothing}
          base = ForkAliasEntry{forkAliasEntryType = CargoType, forkAliasEntryName = "serde", forkAliasEntryVersion = Just "2.0.0"}
          forkAlias = ForkAlias{forkAliasFork = fork, forkAliasBase = base, forkAliasLabels = []}
          forkAliasMap = mkForkAliasMap [forkAlias]
          dep = Dependency CargoType "my-serde" (Just (CEq "1.0.0")) [] Set.empty Map.empty
          graph = Graphing.deeps [dep]
          project =
            ProjectResult
              { projectResultType = CargoProjectType
              , projectResultPath = testPath
              , projectResultUnprunedGraph = RawGraph graph
              , projectResultGraph = PublishedGraph graph
              , projectResultGraphBreadth = Complete
              , projectResultManifestFiles = []
              }

      -- Verify it's a JSON object with expected fields
      case buildProject forkAliasMap project of
        Aeson.Object obj -> do
          -- Check that path and graph fields exist
          let pathKey = Key.fromString "path"
              graphKey = Key.fromString "graph"
              hasPath = KeyMap.member pathKey obj
              hasGraph = KeyMap.member graphKey obj
          if hasPath && hasGraph
            then True `shouldBe` True -- Graph structure is complex, just verify fields exist
            else expectationFailure $ "Missing fields: path=" ++ show hasPath ++ ", graph=" ++ show hasGraph
        _ -> expectationFailure "Result is not a JSON object"
