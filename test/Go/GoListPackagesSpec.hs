{-# LANGUAGE QuasiQuotes #-}

module Go.GoListPackagesSpec (
  spec,
) where

import Control.Algebra (run)
import Control.Carrier.Diagnostics (runDiagnostics)
import Control.Carrier.Stack (runStack)
import Data.ByteString.Lazy (ByteString)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import DepTypes (
  DepEnvironment (EnvProduction),
  DepType (GoType, UnresolvedPathType),
  Dependency (..),
  VerConstraint (CEq),
 )
import GraphUtil (expectDirect, expectGraphEqual)
import Graphing qualified (Graphing, direct, edge)
import Path (Abs, Dir, Path)
import Path.IO (getCurrentDir)
import ResultUtil (assertOnSuccess)
import Strategy.Go.GoListPackages (GoModule (..), GoPackage (..), ImportPath (..), ModulePath (ModulePath), buildGraph, toGoModVersion)
import Strategy.Go.Transitive (decodeMany)
import Test.Hspec (Spec, describe, it, runIO, shouldBe)
import Text.RawString.QQ (r)

-- In this set of packages there are two main modules.
-- In the resulting graph expect each main module to be absent, with it's dependencies
multipleMains :: [GoPackage]
multipleMains =
  [ GoPackage
      { importPath = ImportPath "main1/pkg1"
      , standard = False
      , moduleInfo =
          Just
            GoModule
              { modulePath = ModulePath "main1"
              , version = toGoModVersion "1.0.0"
              , indirect = False
              , isMainModule = True
              , replacement = Nothing
              }
      , packageDeps = [ImportPath "moduleB/pkg1"]
      , listError = Nothing
      , testDeps = []
      }
  , GoPackage
      { importPath = ImportPath "main2/pkg1"
      , standard = False
      , moduleInfo =
          Just
            GoModule
              { modulePath = ModulePath "main2"
              , version = toGoModVersion "1.0.0"
              , indirect = False
              , isMainModule = True
              , replacement = Nothing
              }
      , packageDeps =
          [ImportPath "moduleA/directDep"]
      , listError = Nothing
      , testDeps = []
      }
  , moduleAPkg
  , GoPackage
      { importPath = ImportPath "moduleB/pkg1"
      , standard = False
      , moduleInfo =
          Just
            GoModule
              { modulePath = ModulePath "moduleB"
              , version = toGoModVersion "1.0.0"
              , indirect = False
              , isMainModule = False
              , replacement = Nothing
              }
      , packageDeps = []
      , listError = Nothing
      , testDeps = []
      }
  ]

multipleMainsExpected :: Graphing.Graphing Dependency
multipleMainsExpected =
  Graphing.direct moduleA
    <> Graphing.direct moduleB

-- These packages are set up to test the following features:
--
-- 1. Direct/deep/transitive deps.
-- 2. Local path replacement.
-- 3. Module replacement.
-- 4. Eliminating the C special package.
-- 5. Eliminating path dependencies and their transitive deps.
testPackages :: [GoPackage]
testPackages =
  [ GoPackage
      { importPath = ImportPath "main/pkg1"
      , standard = False
      , moduleInfo =
          Just
            GoModule
              { modulePath = ModulePath "main"
              , version = toGoModVersion "1.0.0"
              , indirect = False
              , isMainModule = True
              , replacement = Nothing
              }
      , packageDeps =
          [ ImportPath "moduleA/directDep"
          , ImportPath "replacedModule/pkg1"
          , ImportPath "pathDepReplaced/pkg1"
          , -- C is a special package for use with Go's FFI.
            -- It should be totally ignored by the graphing function.
            ImportPath "C"
          ]
      , listError = Nothing
      , testDeps = [ImportPath "testMod/testPkg1"]
      }
  , moduleAPkg
  , -- The following is a module that should be replaced with another module.
    GoPackage
      { importPath = ImportPath "replacedModule/pkg1"
      , standard = False
      , moduleInfo =
          Just
            GoModule
              { modulePath = ModulePath "replacedModule"
              , version = toGoModVersion "1.0.0"
              , indirect = False
              , isMainModule = False
              , replacement =
                  Just
                    GoModule
                      { modulePath = ModulePath "moduleReplacement"
                      , -- This is a pseudo version, it should map to a dep with just the hash.
                        version = toGoModVersion "v0.0.0-20230129154200-a960b3787bd2"
                      , indirect = False
                      , isMainModule = False
                      , replacement = Nothing
                      }
              }
      , -- Even with replacements, dependencies still appear in the graph
        packageDeps = [ImportPath "moduleA/directDep"]
      , listError = Nothing
      , testDeps = []
      }
  , -- The following is a module that should be replaced with a path dep.
    -- It should be removed by the graphing function because it's a path dep.
    GoPackage
      { importPath = ImportPath "pathDepReplaced/pkg1"
      , standard = False
      , moduleInfo =
          Just
            GoModule
              { modulePath = ModulePath "pathDepReplaced"
              , version = toGoModVersion "1.0.0"
              , indirect = False
              , isMainModule = False
              , replacement =
                  Just
                    GoModule
                      { modulePath = ModulePath "../local_package"
                      , version = toGoModVersion "1.0.0"
                      , indirect = False
                      , isMainModule = False
                      , replacement = Nothing
                      }
              }
      , packageDeps = [ImportPath "pathDepDependency/pkg1"]
      , listError = Nothing
      , testDeps = []
      }
  , -- The following is a module that is depended on only by a path dep.
    -- It should not appear in the result graph.
    GoPackage
      { importPath = ImportPath "pathDepDependency/pkg1"
      , standard = False
      , moduleInfo =
          Just
            GoModule
              { modulePath = ModulePath "pathDepDependency"
              , version = toGoModVersion "1.0.0"
              , indirect = True
              , isMainModule = False
              , replacement = Nothing
              }
      , packageDeps = []
      , listError = Nothing
      , testDeps = []
      }
  , GoPackage
      { importPath = ImportPath "testMod/testPkg1"
      , standard = False
      , moduleInfo =
          Just
            GoModule
              { modulePath = ModulePath "testMod"
              , version = toGoModVersion "1.0.0"
              , indirect = True
              , isMainModule = False
              , replacement = Nothing
              }
      , packageDeps = []
      , listError = Nothing
      , testDeps = [ImportPath "transitiveTestMod/testPkg2"]
      }
  , GoPackage
      { importPath = ImportPath "transitiveTestMod/testPkg2"
      , standard = False
      , moduleInfo =
          Just
            GoModule
              { modulePath = ModulePath "transitiveTestMod"
              , version = toGoModVersion "1.0.0"
              , indirect = True
              , isMainModule = False
              , replacement = Nothing
              }
      , packageDeps = []
      , listError = Nothing
      , testDeps = []
      }
  ]

moduleAPkg :: GoPackage
moduleAPkg =
  GoPackage
    { importPath = ImportPath "moduleA/directDep"
    , standard = False
    , moduleInfo =
        Just
          GoModule
            { modulePath = ModulePath "moduleA"
            , version = toGoModVersion "1.0.0"
            , indirect = False
            , isMainModule = False
            , replacement = Nothing
            }
    , packageDeps = []
    , listError = Nothing
    , testDeps = []
    }

moduleA :: Dependency
moduleA =
  Dependency
    { dependencyType = GoType
    , dependencyName = "moduleA"
    , dependencyVersion = Just $ CEq "1.0.0"
    , dependencyLocations = []
    , dependencyEnvironments = Set.singleton EnvProduction
    , dependencyTags = Map.empty
    }

moduleB :: Dependency
moduleB =
  Dependency
    { dependencyType = GoType
    , dependencyName = "moduleB"
    , dependencyVersion = Just $ CEq "1.0.0"
    , dependencyLocations = []
    , dependencyEnvironments = Set.singleton EnvProduction
    , dependencyTags = Map.empty
    }

replacedModule :: Dependency
replacedModule =
  Dependency
    { dependencyType = GoType
    , dependencyName = "moduleReplacement"
    , dependencyVersion = Just $ CEq "a960b3787bd2"
    , dependencyLocations = []
    , dependencyEnvironments = Set.singleton EnvProduction
    , dependencyTags = Map.empty
    }

pathModule :: Dependency
pathModule =
  Dependency
    { dependencyType = UnresolvedPathType
    , dependencyName = "../local_package"
    , dependencyVersion = Just $ CEq "1.0.0"
    , dependencyLocations = []
    , dependencyEnvironments = Set.singleton EnvProduction
    , dependencyTags = Map.empty
    }

pathDepPkgModule :: Dependency
pathDepPkgModule =
  Dependency
    { dependencyType = GoType
    , dependencyName = "pathDepDependency"
    , dependencyVersion = Just $ CEq "1.0.0"
    , dependencyLocations = []
    , dependencyEnvironments = Set.singleton EnvProduction
    , dependencyTags = Map.empty
    }

expectedGraph :: Graphing.Graphing Dependency
expectedGraph =
  Graphing.direct replacedModule
    <> Graphing.direct moduleA
    <> Graphing.direct pathModule
    <> Graphing.edge replacedModule moduleA
    <> Graphing.edge pathModule pathDepPkgModule

buildGraphSpec :: Path Abs Dir -> Spec
buildGraphSpec dummyPath = it "Graphs modules based on package dependencies" $ do
  let result = run . runStack . runDiagnostics . buildGraph dummyPath $ testPackages
  assertOnSuccess result $ \_ (graph, _) -> graph `expectGraphEqual` expectedGraph

multipleMainSpec :: Path Abs Dir -> Spec
multipleMainSpec dummyPath =
  it "Graphs module deps when there are multiple main modules" $ do
    let result = run . runStack . runDiagnostics . buildGraph dummyPath $ multipleMains
    assertOnSuccess result $ \_ (graph, _) -> graph `expectGraphEqual` multipleMainsExpected

-- | A package of module @modInfo@ importing @deps@, as @go list -json@ lists it.
pkg :: Text -> GoModule -> [ImportPath] -> GoPackage
pkg path modInfo deps =
  GoPackage
    { importPath = ImportPath path
    , standard = False
    , moduleInfo = Just modInfo
    , packageDeps = deps
    , listError = Nothing
    , testDeps = []
    }

-- | A dependency module that is neither the main module nor replaced.
goModule :: Text -> Text -> Bool -> GoModule
goModule path ver isIndirect =
  GoModule
    { modulePath = ModulePath path
    , version = toGoModVersion ver
    , indirect = isIndirect
    , isMainModule = False
    , replacement = Nothing
    }

goDep :: Text -> Text -> Dependency
goDep name ver = moduleA{dependencyName = name, dependencyVersion = Just $ CEq ver}

-- The standard library package as @go list@ lists it: no module.
fmtPkg :: GoPackage
fmtPkg =
  GoPackage
    { importPath = ImportPath "fmt"
    , standard = True
    , moduleInfo = Nothing
    , packageDeps = [ImportPath "errors"]
    , listError = Nothing
    , testDeps = []
    }

-- The main module imports moduleA, which imports a module the project pins
-- with a replace directive. @go list -json@ sets Indirect on the module
-- itself; its Replace object carries only the replacement's path and version
-- (cmd/go/internal/modload/build.go), so the replacement is never indirect.
replacedIndirect :: [GoPackage]
replacedIndirect =
  [ pkg "main/pkg1" (goModule "main" "1.0.0" False){isMainModule = True} [ImportPath "moduleA/directDep"]
  , moduleAPkg{packageDeps = [ImportPath "pinned/pkg1"]}
  , pkg "pinned/pkg1" (goModule "pinned" "v1.0.0" True){replacement = Just (goModule "pinned" "v1.0.1" False)} []
  ]

replacedIndirectExpected :: Graphing.Graphing Dependency
replacedIndirectExpected = Graphing.direct moduleA <> Graphing.edge moduleA (goDep "pinned" "v1.0.1")

-- A standard library import beside modules whose versions carry build
-- metadata and a pre-release identifier.
stdlibAndVersions :: [GoPackage]
stdlibAndVersions =
  [ pkg "main/pkg1" (goModule "main" "1.0.0" False){isMainModule = True} [ImportPath "fmt", ImportPath "incompat/pkg1", ImportPath "pre/pkg1"]
  , fmtPkg
  , pkg "incompat/pkg1" (goModule "incompat" "v1.2.3+incompatible" False) [ImportPath "fmt"]
  , pkg "pre/pkg1" (goModule "pre" "v1.0.0-rc92" False) []
  ]

stdlibAndVersionsExpected :: Graphing.Graphing Dependency
stdlibAndVersionsExpected = Graphing.direct (goDep "incompat" "v1.2.3") <> Graphing.direct (goDep "pre" "v1.0.0-rc92")

-- Two package objects as @go list -e -json -deps all@ prints them, back to
-- back: a standard library package, then a package of an indirect module that
-- a replace directive pins. Trimmed to the keys FOSSA reads.
goListOutput :: ByteString
goListOutput =
  [r|{
  "ImportPath": "fmt",
  "Standard": true,
  "Imports": ["errors"]
}
{
  "ImportPath": "golang.org/x/text/unicode/norm",
  "Module": {
    "Path": "golang.org/x/text",
    "Version": "v0.3.7",
    "Replace": {
      "Path": "golang.org/x/text",
      "Version": "v0.3.8"
    },
    "Indirect": true
  },
  "Imports": ["fmt", "golang.org/x/text/transform"],
  "TestImports": ["testing"]
}
|]

goListOutputPackages :: [GoPackage]
goListOutputPackages =
  [ fmtPkg
  , (pkg "golang.org/x/text/unicode/norm" textModule [ImportPath "fmt", ImportPath "golang.org/x/text/transform"]){testDeps = [ImportPath "testing"]}
  ]
  where
    textModule = (goModule "golang.org/x/text" "v0.3.7" True){replacement = Just (goModule "golang.org/x/text" "v0.3.8" False)}

replacedIndirectSpec :: Path Abs Dir -> Spec
replacedIndirectSpec dummyPath =
  it "Keeps a module pinned by a replace directive indirect" $ do
    let result = run . runStack . runDiagnostics . buildGraph dummyPath $ replacedIndirect
    assertOnSuccess result $ \_ (graph, _) -> do
      graph `expectGraphEqual` replacedIndirectExpected
      expectDirect [moduleA] graph

stdlibAndVersionsSpec :: Path Abs Dir -> Spec
stdlibAndVersionsSpec dummyPath =
  it "Drops standard library packages and strips build metadata from versions" $ do
    let result = run . runStack . runDiagnostics . buildGraph dummyPath $ stdlibAndVersions
    assertOnSuccess result $ \_ (graph, _) -> do
      graph `expectGraphEqual` stdlibAndVersionsExpected
      expectDirect [goDep "incompat" "v1.2.3", goDep "pre" "v1.0.0-rc92"] graph

decodeSpec :: Spec
decodeSpec =
  it "Decodes consecutive package objects, replacements and test imports included" $
    decodeMany goListOutput `shouldBe` Right goListOutputPackages

spec :: Spec
spec = do
  currDir <- runIO getCurrentDir
  describe "Graphing deps with go list -json -deps all" $ do
    buildGraphSpec currDir
    multipleMainSpec currDir
    replacedIndirectSpec currDir
    stdlibAndVersionsSpec currDir
    decodeSpec
