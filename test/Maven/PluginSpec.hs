{-# LANGUAGE QuasiQuotes #-}

module Maven.PluginSpec (spec) where

import Control.Effect.Lift (sendIO)
import Data.Aeson (eitherDecode)
import Data.ByteString.Lazy.Char8 qualified as BS
import Data.Map qualified as Map
import Data.Text (Text)
import Path (Abs, File, Path, parent, reldir, relfile, toFilePath, (</>))
import Path.IO qualified as PIO
import Strategy.Maven.Plugin (
  Artifact (..),
  DepGraph (..),
  DepGraphArtifact (..),
  DepGraphEdge (..),
  Edge (..),
  PluginOutput (..),
  augmentWithDuplicateEdges,
  depGraphPlugin,
  depGraphToPluginOutput,
  deriveVerboseGraphPaths,
  parseAggregateGraph,
  parseVerboseGraphs,
  withUnpackedPlugin,
 )
import Strategy.Maven.Pom.PomFile (MavenCoordinate (..), Pom (..), PomBuild (..))
import System.Directory qualified as Dir
import System.FilePath qualified as FP
import Test.Effect (
  expectFatal',
  it',
  itWithTempDir',
  shouldBe',
  shouldContain',
  shouldSatisfy',
 )
import Test.Hspec (Spec, describe, it, shouldBe)
import Text.RawString.QQ (r)

spec :: Spec
spec = do
  verboseGraphParsingSpec
  augmentWithDuplicateEdgesSpec
  verboseGraphCollectionSpec
  deriveVerboseGraphPathsSpec
  parseAggregateGraphSpec
  depGraphToPluginOutputSpec
  withUnpackedPluginSpec

-- | 'withUnpackedPlugin' unpacks the plugin jar into a scratch directory and
-- must clean it up on a best-effort basis. If the directory is already gone
-- when cleanup runs (e.g. an OS temp reaper removed it, or a concurrent task
-- did), cleanup must not turn that into a fatal, analysis-wide error such as
-- @An exception occurred: /tmp/fossa-maven-... removeDirectoryRecursive:getSymbolicLinkStatus: does not exist@.
withUnpackedPluginSpec :: Spec
withUnpackedPluginSpec =
  describe "withUnpackedPlugin" $
    it' "does not fail when the scratch directory is already gone at cleanup time" $ do
      result <- withUnpackedPlugin depGraphPlugin $ \pluginJarFilepath -> do
        -- Simulate the scratch directory vanishing before cleanup runs.
        sendIO $ Dir.removeDirectoryRecursive (FP.takeDirectory pluginJarFilepath)
        pure (42 :: Int)
      result `shouldBe'` (42 :: Int)

-- | The @graph@ goal is not an aggregator: in a multi-module build it runs once
-- per reactor module, writing into each module's own build directory.
-- 'parseVerboseGraphs' must collect every such file — from derived locations
-- when possible, via a tree-walk fallback only when derivation fails or an
-- expected file is absent (the stray decoy proves whether the walk ran).
verboseGraphCollectionSpec :: Spec
verboseGraphCollectionSpec = do
  let fossaFile = [relfile|fossa-depgraph-verbose.json|]
      coordA = MavenCoordinate "g" "a" "1.0.0"
      coordC = MavenCoordinate "g" "c" "1.0.0"
      pomEntry coord' path builds =
        ( path
        , Pom
            { pomCoord = coord'
            , pomParentCoord = Nothing
            , pomProperties = Map.empty
            , pomDependencyManagement = Map.empty
            , pomDependencies = Map.empty
            , pomLicenses = []
            , pomBuilds = builds
            }
        )
      closurePoms tmpdir =
        Map.fromList
          [ (coordA, pomEntry coordA (tmpdir </> [reldir|mod-a/|] </> [relfile|pom.xml|]) Map.empty)
          , (coordC, pomEntry coordC (tmpdir </> [reldir|mod-c/|] </> [relfile|pom.xml|]) Map.empty)
          ]
      -- Lives where no closure module could write it: only the walk fallback can find it.
      decoyFile tmpdir = tmpdir </> [reldir|stray/|] </> fossaFile
      writeJson path contents = do
        sendIO $ PIO.createDirIfMissing True (parent path)
        sendIO $ BS.writeFile (toFilePath path) contents
  describe "parseVerboseGraphs" $ do
    itWithTempDir' "collects each module's graph from derived locations without walking the tree" $ \tmpdir -> do
      writeJson (tmpdir </> [reldir|mod-a/target/|] </> fossaFile) verboseGraphJson
      writeJson (tmpdir </> [reldir|mod-c/target/|] </> fossaFile) verboseGraphJson
      writeJson (decoyFile tmpdir) decoyGraphJson
      graphs <- parseVerboseGraphs (closurePoms tmpdir) tmpdir
      shouldSatisfy' graphs ((== 2) . length)
    itWithTempDir' "falls back to a tree walk when an expected file is missing" $ \tmpdir -> do
      writeJson (tmpdir </> [reldir|mod-a/target/|] </> fossaFile) verboseGraphJson
      -- mod-c's expected file deliberately absent
      writeJson (decoyFile tmpdir) decoyGraphJson
      graphs <- parseVerboseGraphs (closurePoms tmpdir) tmpdir
      shouldSatisfy' graphs ((== 2) . length)
      -- the walk found the stray file, so it really ran
      shouldContain' graphs [decoyGraph]
    itWithTempDir' "falls back to a tree walk when derivation is impossible (interpolated build dir)" $ \tmpdir -> do
      writeJson (tmpdir </> [reldir|mod-a/target/|] </> fossaFile) verboseGraphJson
      writeJson (tmpdir </> [reldir|mod-c/target/|] </> fossaFile) verboseGraphJson
      writeJson (decoyFile tmpdir) decoyGraphJson
      let badClosure =
            Map.singleton
              coordA
              ( pomEntry
                  coordA
                  (tmpdir </> [reldir|mod-a/|] </> [relfile|pom.xml|])
                  (Map.singleton (("g", "a") :: (Text, Text)) (Just (PomBuild{pomBuildFinalName = Nothing, pomBuildOutputDirectory = Just "${build.dir}"})))
              )
      graphs <- parseVerboseGraphs badClosure tmpdir
      shouldSatisfy' graphs ((== 3) . length)
    itWithTempDir' "warns and returns [] when no verbose graph files are found for a non-empty closure" $ \tmpdir -> do
      -- nothing written anywhere under tmpdir: both derived files absent,
      -- the walk finds nothing, and the closure is non-empty; recovery stays
      -- non-fatal so analysis proceeds on the aggregate output alone
      graphs <- parseVerboseGraphs (closurePoms tmpdir) tmpdir
      shouldSatisfy' graphs null

-- | The per-module verbose graph locations are derived from the closure poms:
-- a declared literal '<build><directory>' wins, otherwise Maven's default
-- 'target/' under the module; any unresolvable ('${...}') directory poisons
-- the whole derivation so callers can fall back to a tree walk.
deriveVerboseGraphPathsSpec :: Spec
deriveVerboseGraphPathsSpec = do
  let fossaJson = [relfile|fossa-depgraph-verbose.json|]
      -- Paths are built from a temp dir at runtime: compile-time absolute
      -- literals ([absfile|/proj/...|]) are not valid on every platform.
      pomAtPath path coord' builds =
        ( path
        , Pom
            { pomCoord = coord'
            , pomParentCoord = Nothing
            , pomProperties = Map.empty
            , pomDependencyManagement = Map.empty
            , pomDependencies = Map.empty
            , pomLicenses = []
            , pomBuilds = builds
            }
        )
      coord g a = MavenCoordinate g a "1.0.0"
      build :: Maybe Text -> PomBuild
      build dir = PomBuild{pomBuildFinalName = Nothing, pomBuildOutputDirectory = dir}
  describe "deriveVerboseGraphPaths" $ do
    itWithTempDir' "defaults to target/ under the module dir" $ \tmpdir -> do
      let modAPath = tmpdir </> [reldir|mod-a/|] </> [relfile|pom.xml|]
      deriveVerboseGraphPaths (Map.singleton (coord "g" "a") (pomAtPath modAPath (coord "g" "a") Map.empty))
        `shouldBe'` Just [parent modAPath </> [reldir|target/|] </> fossaJson]
    itWithTempDir' "honors a literal relative build directory" $ \tmpdir -> do
      let modAPath = tmpdir </> [reldir|mod-a/|] </> [relfile|pom.xml|]
      deriveVerboseGraphPaths
        ( Map.singleton
            (coord "g" "a")
            (pomAtPath modAPath (coord "g" "a") (Map.singleton (("g", "a") :: (Text, Text)) (Just (build (Just "out")))))
        )
        `shouldBe'` Just [parent modAPath </> [reldir|out/|] </> fossaJson]
    itWithTempDir' "honors a nested build directory" $ \tmpdir -> do
      let modAPath = tmpdir </> [reldir|mod-a/|] </> [relfile|pom.xml|]
      deriveVerboseGraphPaths
        ( Map.singleton
            (coord "g" "a")
            (pomAtPath modAPath (coord "g" "a") (Map.singleton (("g", "a") :: (Text, Text)) (Just (build (Just "build/nested")))))
        )
        `shouldBe'` Just [parent modAPath </> [reldir|build/nested/|] </> fossaJson]
    itWithTempDir' "returns Nothing when a build directory is property-interpolated" $ \tmpdir -> do
      let modAPath = tmpdir </> [reldir|mod-a/|] </> [relfile|pom.xml|]
      deriveVerboseGraphPaths
        ( Map.singleton
            (coord "g" "a")
            (pomAtPath modAPath (coord "g" "a") (Map.singleton (("g", "a") :: (Text, Text)) (Just (build (Just "${build.dir}")))))
        )
        `shouldBe'` Nothing
    itWithTempDir' "returns Nothing if any module's directory is unresolvable" $ \tmpdir -> do
      let modAPath = tmpdir </> [reldir|mod-a/|] </> [relfile|pom.xml|]
          modBPath = tmpdir </> [reldir|mod-b/|] </> [relfile|pom.xml|]
      deriveVerboseGraphPaths
        ( Map.fromList
            [ ((coord "g" "a") :: MavenCoordinate, pomAtPath modAPath (coord "g" "a") (Map.singleton (("g", "a") :: (Text, Text)) (Just (build (Just "out")))))
            , (coord "g" "b", pomAtPath modBPath (coord "g" "b") (Map.singleton (("g", "b") :: (Text, Text)) (Just (build (Just "${build.dir}")))))
            ]
        )
        `shouldBe'` Nothing
    it "handles an empty closure" $
      deriveVerboseGraphPaths (Map.empty :: Map.Map MavenCoordinate (Path Abs File, Pom)) `shouldBe` Just []

-- | 'parseAggregateGraph' must keep reading exactly what the plugin's
-- @aggregate@ goal writes ('dependency-graph.json' inside @-DoutputDirectory@).
parseAggregateGraphSpec :: Spec
parseAggregateGraphSpec =
  describe "parseAggregateGraph" $ do
    itWithTempDir' "parses the aggregate goal's json output" $ \tmpdir -> do
      sendIO $ BS.writeFile (toFilePath (tmpdir </> [relfile|dependency-graph.json|])) aggregateJsonFixture
      graph <- parseAggregateGraph tmpdir
      graph `shouldBe'` expectedAggregateGraph
    itWithTempDir' "raises a fatal parse error on malformed output" $ \tmpdir -> do
      sendIO $ BS.writeFile (toFilePath (tmpdir </> [relfile|dependency-graph.json|])) (BS.pack "@@not-a-dependency-graph@@")
      expectFatal' (parseAggregateGraph tmpdir)

-- | Captured from the real plugin:
-- 'mvn com.github.ferstl:depgraph-maven-plugin:4.0.1:aggregate -DgraphFormat=json ...' on a
-- 3-module reactor. mod-a depends on mod-b and junit; mod-c depends on junit
-- (test), the test-jar of mod-b (test) and an optional slf4j-api.
aggregateJsonFixture :: BS.ByteString
aggregateJsonFixture =
  BS.pack
    [r|{
  "graphName" : "parent",
  "artifacts" : [ {
    "id" : "org.example:mod-a:jar",
    "numericId" : 1,
    "groupId" : "org.example",
    "artifactId" : "mod-a",
    "version" : "1.0.0",
    "optional" : false,
    "scopes" : [ "compile" ],
    "types" : [ "jar" ]
  }, {
    "id" : "org.example:mod-b:jar",
    "numericId" : 2,
    "groupId" : "org.example",
    "artifactId" : "mod-b",
    "version" : "1.0.0",
    "optional" : false,
    "scopes" : [ "compile" ],
    "types" : [ "jar" ]
  }, {
    "id" : "junit:junit:jar",
    "numericId" : 3,
    "groupId" : "junit",
    "artifactId" : "junit",
    "version" : "4.13.2",
    "optional" : false,
    "scopes" : [ "test" ],
    "types" : [ "jar" ]
  }, {
    "id" : "org.hamcrest:hamcrest-core:jar",
    "numericId" : 4,
    "groupId" : "org.hamcrest",
    "artifactId" : "hamcrest-core",
    "version" : "1.3",
    "optional" : false,
    "scopes" : [ "compile", "test" ],
    "types" : [ "jar" ]
  }, {
    "id" : "org.example:mod-c:jar",
    "numericId" : 5,
    "groupId" : "org.example",
    "artifactId" : "mod-c",
    "version" : "1.0.0",
    "optional" : false,
    "scopes" : [ "compile" ],
    "types" : [ "jar" ]
  }, {
    "id" : "org.example:mod-b:test-jar:tests",
    "numericId" : 6,
    "groupId" : "org.example",
    "artifactId" : "mod-b",
    "version" : "1.0.0",
    "optional" : false,
    "classifiers" : [ "tests" ],
    "scopes" : [ "test" ],
    "types" : [ "test-jar" ]
  }, {
    "id" : "org.slf4j:slf4j-api:jar",
    "numericId" : 7,
    "groupId" : "org.slf4j",
    "artifactId" : "slf4j-api",
    "version" : "1.7.30",
    "optional" : true,
    "scopes" : [ "compile" ],
    "types" : [ "jar" ]
  } ],
  "dependencies" : [ {
    "from" : "org.example:mod-a:jar",
    "to" : "org.example:mod-b:jar",
    "numericFrom" : 0,
    "numericTo" : 1,
    "resolution" : "INCLUDED"
  }, {
    "from" : "junit:junit:jar",
    "to" : "org.hamcrest:hamcrest-core:jar",
    "numericFrom" : 2,
    "numericTo" : 3,
    "resolution" : "INCLUDED"
  }, {
    "from" : "org.example:mod-a:jar",
    "to" : "junit:junit:jar",
    "numericFrom" : 0,
    "numericTo" : 2,
    "resolution" : "INCLUDED"
  }, {
    "from" : "org.example:mod-c:jar",
    "to" : "junit:junit:jar",
    "numericFrom" : 4,
    "numericTo" : 2,
    "resolution" : "INCLUDED"
  }, {
    "from" : "org.example:mod-c:jar",
    "to" : "org.example:mod-b:test-jar:tests",
    "numericFrom" : 4,
    "numericTo" : 5,
    "resolution" : "INCLUDED"
  }, {
    "from" : "org.example:mod-c:jar",
    "to" : "org.slf4j:slf4j-api:jar",
    "numericFrom" : 4,
    "numericTo" : 6,
    "resolution" : "INCLUDED"
  } ]
}|]

expectedAggregateGraph :: DepGraph
expectedAggregateGraph =
  DepGraph
    { graphArtifacts =
        [ DepGraphArtifact "org.example:mod-a:jar" "org.example" "mod-a" "1.0.0" ["compile"] False
        , DepGraphArtifact "org.example:mod-b:jar" "org.example" "mod-b" "1.0.0" ["compile"] False
        , DepGraphArtifact "junit:junit:jar" "junit" "junit" "4.13.2" ["test"] False
        , DepGraphArtifact "org.hamcrest:hamcrest-core:jar" "org.hamcrest" "hamcrest-core" "1.3" ["compile", "test"] False
        , DepGraphArtifact "org.example:mod-c:jar" "org.example" "mod-c" "1.0.0" ["compile"] False
        , DepGraphArtifact "org.example:mod-b:test-jar:tests" "org.example" "mod-b" "1.0.0" ["test"] False
        , DepGraphArtifact "org.slf4j:slf4j-api:jar" "org.slf4j" "slf4j-api" "1.7.30" ["compile"] True
        ]
    , graphEdges =
        [ DepGraphEdge "org.example:mod-a:jar" "org.example:mod-b:jar" "INCLUDED"
        , DepGraphEdge "junit:junit:jar" "org.hamcrest:hamcrest-core:jar" "INCLUDED"
        , DepGraphEdge "org.example:mod-a:jar" "junit:junit:jar" "INCLUDED"
        , DepGraphEdge "org.example:mod-c:jar" "junit:junit:jar" "INCLUDED"
        , DepGraphEdge "org.example:mod-c:jar" "org.example:mod-b:test-jar:tests" "INCLUDED"
        , DepGraphEdge "org.example:mod-c:jar" "org.slf4j:slf4j-api:jar" "INCLUDED"
        ]
    }

expectedAggregateOutput :: PluginOutput
expectedAggregateOutput =
  PluginOutput
    { outArtifacts =
        [ Artifact 0 "org.example" "mod-a" "1.0.0" ["compile"] False True
        , Artifact 1 "org.example" "mod-b" "1.0.0" ["compile"] False False
        , Artifact 2 "junit" "junit" "4.13.2" ["test"] False False
        , Artifact 3 "org.hamcrest" "hamcrest-core" "1.3" ["compile", "test"] False False
        , Artifact 4 "org.example" "mod-c" "1.0.0" ["compile"] False True
        , Artifact 5 "org.example" "mod-b" "1.0.0" ["test"] False False
        , Artifact 6 "org.slf4j" "slf4j-api" "1.7.30" ["compile"] True False
        ]
    , outEdges =
        [ Edge 0 1
        , Edge 2 3
        , Edge 0 2
        , Edge 4 2
        , Edge 4 5
        , Edge 4 6
        ]
    }

depGraphToPluginOutputSpec :: Spec
depGraphToPluginOutputSpec =
  describe "depGraphToPluginOutput" $ do
    it "should convert artifacts and edges, marking the graph's roots as direct" $
      depGraphToPluginOutput expectedAggregateGraph `shouldBe` expectedAggregateOutput

    it "should keep a root direct when only a recovered duplicate edge points at it" $ do
      let recovered = DepGraphEdge "junit:junit:jar" "org.example:mod-c:jar" "OMITTED_FOR_DUPLICATE"
          output = depGraphToPluginOutput expectedAggregateGraph{graphEdges = graphEdges expectedAggregateGraph <> [recovered]}
      outArtifacts output `shouldBe` outArtifacts expectedAggregateOutput
      outEdges output `shouldBe` outEdges expectedAggregateOutput <> [Edge 2 4]

    it "should emit an edge once when it is both included and recovered" $ do
      let recovered = DepGraphEdge "org.example:mod-a:jar" "junit:junit:jar" "OMITTED_FOR_DUPLICATE"
      depGraphToPluginOutput expectedAggregateGraph{graphEdges = graphEdges expectedAggregateGraph <> [recovered]}
        `shouldBe` expectedAggregateOutput

-- | depgraph JSON with @showDuplicates=true@. The numeric ids deliberately do
-- not line up: depgraph numbers artifacts and edge endpoints independently, so
-- edges must join to artifacts via the string ids.
verboseGraphJson :: BS.ByteString
verboseGraphJson =
  BS.pack
    [r|{
  "graphName": "example",
  "artifacts": [
    { "id": "org.example:app:jar", "numericId": 7, "groupId": "org.example", "artifactId": "app", "version": "1.0.0", "scopes": [], "types": ["jar"] },
    { "id": "org.apache.poi:poi-ooxml:jar", "numericId": 3, "groupId": "org.apache.poi", "artifactId": "poi-ooxml", "version": "5.2.5", "scopes": ["compile"], "types": ["jar"] },
    { "id": "org.apache.logging.log4j:log4j-api:jar", "numericId": 9, "groupId": "org.apache.logging.log4j", "artifactId": "log4j-api", "version": "2.21.1", "scopes": ["compile"], "types": ["jar"] },
    { "id": "org.apache.logging.log4j:log4j-core:jar", "numericId": 1, "groupId": "org.apache.logging.log4j", "artifactId": "log4j-core", "version": "2.21.1", "scopes": ["compile"], "types": ["jar"] }
  ],
  "dependencies": [
    { "from": "org.example:app:jar", "to": "org.apache.poi:poi-ooxml:jar", "numericFrom": 1, "numericTo": 2, "resolution": "INCLUDED" },
    { "from": "org.example:app:jar", "to": "org.apache.logging.log4j:log4j-core:jar", "numericFrom": 1, "numericTo": 4, "resolution": "INCLUDED" },
    { "from": "org.apache.poi:poi-ooxml:jar", "to": "org.apache.logging.log4j:log4j-api:jar", "numericFrom": 2, "numericTo": 3, "resolution": "INCLUDED" },
    { "from": "org.apache.logging.log4j:log4j-core:jar", "to": "org.apache.logging.log4j:log4j-api:jar", "numericFrom": 4, "numericTo": 3, "resolution": "OMITTED_FOR_DUPLICATE" }
  ]
}|]

expectedVerboseGraph :: DepGraph
expectedVerboseGraph =
  DepGraph
    { graphArtifacts =
        [ DepGraphArtifact "org.example:app:jar" "org.example" "app" "1.0.0" [] False
        , DepGraphArtifact "org.apache.poi:poi-ooxml:jar" "org.apache.poi" "poi-ooxml" "5.2.5" ["compile"] False
        , DepGraphArtifact "org.apache.logging.log4j:log4j-api:jar" "org.apache.logging.log4j" "log4j-api" "2.21.1" ["compile"] False
        , DepGraphArtifact "org.apache.logging.log4j:log4j-core:jar" "org.apache.logging.log4j" "log4j-core" "2.21.1" ["compile"] False
        ]
    , graphEdges =
        [ DepGraphEdge "org.example:app:jar" "org.apache.poi:poi-ooxml:jar" "INCLUDED"
        , DepGraphEdge "org.example:app:jar" "org.apache.logging.log4j:log4j-core:jar" "INCLUDED"
        , DepGraphEdge "org.apache.poi:poi-ooxml:jar" "org.apache.logging.log4j:log4j-api:jar" "INCLUDED"
        , log4jCoreToApi
        ]
    }

log4jCoreToApi :: DepGraphEdge
log4jCoreToApi = DepGraphEdge "org.apache.logging.log4j:log4j-core:jar" "org.apache.logging.log4j:log4j-api:jar" "OMITTED_FOR_DUPLICATE"

-- | A graph that no closure module is expected to produce; used to detect when
-- the tree-walk fallback ran (it is the only thing that could find a file with
-- this content in an unexpected location).
decoyGraphJson :: BS.ByteString
decoyGraphJson =
  BS.pack
    [r|{
  "graphName": "decoy",
  "artifacts": [
    { "id": "org.decoy:stray:jar", "numericId": 1, "groupId": "org.decoy", "artifactId": "stray", "version": "0.0.1", "scopes": [], "types": ["jar"] }
  ],
  "dependencies": []
}|]

decoyGraph :: DepGraph
decoyGraph =
  DepGraph
    { graphArtifacts = [DepGraphArtifact "org.decoy:stray:jar" "org.decoy" "stray" "0.0.1" [] False]
    , graphEdges = []
    }

verboseGraphParsingSpec :: Spec
verboseGraphParsingSpec =
  describe "verbose graph parsing" $
    it "should parse the depgraph plugin's json format" $
      eitherDecode verboseGraphJson `shouldBe` Right expectedVerboseGraph

-- | The aggregate graph for the same build as 'expectedVerboseGraph'.
aggregateGraph :: DepGraph
aggregateGraph =
  DepGraph
    { graphArtifacts =
        [ DepGraphArtifact "org.apache.poi:poi-ooxml:jar" "org.apache.poi" "poi-ooxml" "5.2.5" ["compile"] False
        , DepGraphArtifact "org.apache.logging.log4j:log4j-api:jar" "org.apache.logging.log4j" "log4j-api" "2.21.1" ["compile"] False
        , DepGraphArtifact "org.apache.logging.log4j:log4j-core:jar" "org.apache.logging.log4j" "log4j-core" "2.21.1" ["compile"] False
        ]
    , graphEdges = [poiToLog4jApi]
    }

poiToLog4jApi :: DepGraphEdge
poiToLog4jApi = DepGraphEdge "org.apache.poi:poi-ooxml:jar" "org.apache.logging.log4j:log4j-api:jar" "INCLUDED"

augmentWithDuplicateEdgesSpec :: Spec
augmentWithDuplicateEdgesSpec =
  describe "augmentWithDuplicateEdges" $ do
    it "should add duplicate-resolved edges between existing artifacts" $
      graphEdges (augmentWithDuplicateEdges aggregateGraph [expectedVerboseGraph])
        `shouldBe` [poiToLog4jApi, log4jCoreToApi]

    it "should not modify artifacts" $
      graphArtifacts (augmentWithDuplicateEdges aggregateGraph [expectedVerboseGraph])
        `shouldBe` graphArtifacts aggregateGraph

    it "should ignore included edges and artifacts absent from the aggregate graph" $ do
      let onlyIncluded =
            expectedVerboseGraph
              { graphEdges =
                  [ DepGraphEdge "org.example:app:jar" "org.apache.poi:poi-ooxml:jar" "INCLUDED"
                  , DepGraphEdge "org.apache.poi:poi-ooxml:jar" "org.apache.logging.log4j:log4j-api:jar" "INCLUDED"
                  , DepGraphEdge "org.example:app:jar" "org.apache.logging.log4j:log4j-api:jar" "OMITTED_FOR_DUPLICATE"
                  ]
              }
      augmentWithDuplicateEdges aggregateGraph [onlyIncluded] `shouldBe` aggregateGraph

    it "should ignore edges omitted for a version conflict" $ do
      let conflict = expectedVerboseGraph{graphEdges = [log4jCoreToApi{graphEdgeResolution = "OMITTED_FOR_CONFLICT"}]}
      augmentWithDuplicateEdges aggregateGraph [conflict] `shouldBe` aggregateGraph

    it "should not duplicate an edge that already exists" $ do
      let alreadyPresent = aggregateGraph{graphEdges = [poiToLog4jApi, log4jCoreToApi{graphEdgeResolution = "INCLUDED"}]}
      augmentWithDuplicateEdges alreadyPresent [expectedVerboseGraph, expectedVerboseGraph] `shouldBe` alreadyPresent

    it "should add an edge once when several modules report it" $
      graphEdges (augmentWithDuplicateEdges aggregateGraph [expectedVerboseGraph, expectedVerboseGraph])
        `shouldBe` [poiToLog4jApi, log4jCoreToApi]

    it "should do nothing without verbose graphs" $
      augmentWithDuplicateEdges aggregateGraph [] `shouldBe` aggregateGraph

    -- A jar and the test-jar of the same package share a group, artifact and
    -- version; an edge recovered for one must not land on the other.
    it "should attach an edge to the jar and not to the test-jar of the same package" $ do
      let jar = DepGraphArtifact "org.example:lib:jar" "org.example" "lib" "1.0.0" ["compile"] False
          testJar = DepGraphArtifact "org.example:lib:test-jar:tests" "org.example" "lib" "1.0.0" ["test"] False
          shared = DepGraphArtifact "org.example:shared:jar" "org.example" "shared" "1.0.0" ["compile"] False
          jarToShared = DepGraphEdge "org.example:lib:jar" "org.example:shared:jar" "OMITTED_FOR_DUPLICATE"
          verbose = DepGraph{graphArtifacts = [jar, testJar, shared], graphEdges = [jarToShared]}
      graphEdges (augmentWithDuplicateEdges (DepGraph [jar, testJar, shared] []) [verbose]) `shouldBe` [jarToShared]
      graphEdges (augmentWithDuplicateEdges (DepGraph [testJar, jar, shared] []) [verbose]) `shouldBe` [jarToShared]
      graphEdges (augmentWithDuplicateEdges (DepGraph [testJar, shared] []) [verbose]) `shouldBe` []

    it "should ignore an edge whose artifact resolved to a different version in the module" $ do
      let olderApi = DepGraphArtifact "org.apache.logging.log4j:log4j-api:jar" "org.apache.logging.log4j" "log4j-api" "2.20.0" ["compile"] False
          verbose = expectedVerboseGraph{graphArtifacts = olderApi : filter ((/= graphArtifactId olderApi) . graphArtifactId) (graphArtifacts expectedVerboseGraph)}
      augmentWithDuplicateEdges aggregateGraph [verbose] `shouldBe` aggregateGraph
