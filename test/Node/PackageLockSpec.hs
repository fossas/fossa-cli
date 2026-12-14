{-# LANGUAGE TemplateHaskell #-}

module Node.PackageLockSpec (
  spec,
) where

import Data.Aeson (eitherDecodeStrict)
import Data.List (isPrefixOf)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import DepTypes (
  DepEnvironment (EnvDevelopment, EnvProduction),
  DepType (NodeJSType),
  Dependency (..),
  VerConstraint (CEq),
 )
import Effect.ReadFS (readContentsJson)
import GraphUtil (
  expectDep,
  expectDeps,
  expectDeps',
  expectDirect,
  expectDirect',
  expectEdges,
  expectEdges',
 )
import Graphing qualified
import Path (Abs, Dir, Path, mkRelDir, mkRelFile, (</>))
import Path.IO (getCurrentDir)
import Strategy.Node.Npm.PackageLock (
  NpmResolved (NpmResolved, unNpmResolved),
  PkgLockDependency (
    PkgLockDependency,
    depDependencies,
    depDev,
    depRequires,
    depResolved,
    depVersion
  ),
  PkgLockJson (..),
  PkgLockPackage (PkgLockPackage),
  buildGraph,
  pkgPeerDeps,
  pkgResolved,
 )
import Strategy.Node.PackageJson (WorkspacePackageNames (WorkspacePackageNames))
import Test.Effect (it', shouldBe')
import Test.Hspec (Spec, describe, it, runIO, shouldBe, shouldSatisfy)

-- This is a package-lock.json that has a dev dependency (packageOne) with a
-- require, packageTwo, that doesn't exist in either depDependencies or
-- lockDependencies.
mockRequiredMissingDep :: PkgLockJson
mockRequiredMissingDep =
  PkgLockJson
    { lockDependencies =
        Map.fromList
          [
            ( "packageOne"
            , PkgLockDependency
                { depVersion = "1.0.0"
                , depDev = True
                , depResolved = NpmResolved $ Just "https://foo.com"
                , depRequires = Map.fromList [("packageTwo", "2.0.0")]
                , depDependencies = Map.empty
                }
            )
          ,
            ( "packageThree"
            , PkgLockDependency
                { depVersion = "3.0.0"
                , depDev = False
                , depResolved = NpmResolved $ Just "https://bar.com"
                , depRequires = Map.empty
                , depDependencies = Map.empty
                }
            )
          ]
    , lockPackages = Map.empty
    }

mockDevRequireMissingDependency :: Dependency
mockDevRequireMissingDependency =
  Dependency
    { dependencyType = NodeJSType
    , dependencyName = "packageTwo"
    , dependencyVersion = Just (CEq "2.0.0")
    , dependencyLocations = []
    , dependencyEnvironments = Set.singleton EnvDevelopment
    , dependencyTags = Map.empty
    }

mockNameSpacedPeerDepLock :: PkgLockJson
mockNameSpacedPeerDepLock =
  PkgLockJson
    { lockPackages =
        Map.fromList
          [
            ( "node_modules/@ns/packageOne"
            , PkgLockPackage
                { pkgPeerDeps = Map.fromList [("packageTwo", "2.0.0")]
                , pkgResolved = Just "https://package-one.com/one.tgz"
                }
            )
          ]
    , lockDependencies =
        Map.fromList
          [
            ( "@ns/packageOne"
            , PkgLockDependency
                { depVersion = "1.0.0"
                , depDev = False
                , depResolved = NpmResolved $ Just "https://package-one.com/one.tgz"
                , depRequires = Map.empty -- Map.fromList [("packageThree", "3.0.0")]
                , depDependencies = Map.empty
                }
            )
          ,
            ( "packageTwo"
            , PkgLockDependency
                { depVersion = "2.0.0"
                , depDev = False
                , depResolved = NpmResolved $ Just "https://package-two.com/two.tgz"
                , depRequires = Map.empty
                , depDependencies = Map.empty
                }
            )
          ]
    }

mockNSPeerDepPackageOne :: Dependency
mockNSPeerDepPackageOne =
  Dependency
    { dependencyType = NodeJSType
    , dependencyName = "@ns/packageOne"
    , dependencyVersion = Just (CEq "1.0.0")
    , dependencyLocations = ["https://package-one.com/one.tgz"]
    , dependencyEnvironments = Set.singleton EnvProduction
    , dependencyTags = Map.empty
    }

mockNSPeerDepPackageTwo :: Dependency
mockNSPeerDepPackageTwo =
  Dependency
    { dependencyType = NodeJSType
    , dependencyName = "packageTwo"
    , dependencyVersion = Just (CEq "2.0.0")
    , dependencyLocations = ["https://package-two.com/two.tgz"]
    , dependencyEnvironments = Set.singleton EnvProduction
    , dependencyTags = Map.empty
    }

mockInput :: PkgLockJson
mockInput =
  PkgLockJson
    { lockPackages = Map.empty
    , lockDependencies =
        Map.fromList
          [
            ( "packageOne"
            , PkgLockDependency
                { depVersion = "1.0.0"
                , depDev = False
                , depResolved = NpmResolved $ Just "https://example.com/one.tgz"
                , depRequires = Map.fromList [("packageTwo", "2.0.0"), ("packageSeven", "7.0.0")]
                , depDependencies =
                    Map.fromList
                      [
                        ( "packageTwo"
                        , PkgLockDependency
                            { depVersion = "2.0.0"
                            , depDev = True
                            , depResolved = NpmResolved $ Just "https://example.com/two.tgz"
                            , depRequires = Map.fromList [("packageThree", "3.0.0")]
                            , depDependencies = mempty
                            }
                        )
                      ]
                }
            )
          ,
            ( "packageThree"
            , PkgLockDependency
                { depVersion = "3.0.0"
                , depDev = True
                , depResolved = NpmResolved $ Just "https://example.com/three.tgz"
                , depRequires = Map.fromList [("packageOne", "1.0.0")]
                , depDependencies = mempty
                }
            )
          ,
            ( "packageSeven"
            , PkgLockDependency
                { depVersion = "7.0.0"
                , depDev = False
                , depResolved = NpmResolved $ Just "https://example.com/seven.tgz"
                , depRequires = mempty
                , depDependencies = mempty
                }
            )
          ,
            ( "packageFour"
            , PkgLockDependency
                { depVersion = "file:abc/def"
                , depDev = False
                , depResolved = NpmResolved Nothing
                , depRequires = mempty
                , depDependencies = mempty
                }
            )
          ,
            ( "packageFive"
            , PkgLockDependency
                { depVersion = "5.0.0"
                , depDev = True
                , depResolved = NpmResolved $ Just "https://example.com/five.tgz"
                , depRequires = Map.fromList [("packageSix", "6.0.0")]
                , depDependencies = mempty
                }
            )
          ,
            ( "packageSix"
            , PkgLockDependency
                { depVersion = "6.0.0"
                , depDev = True
                , depResolved = NpmResolved $ Just "https://example.com/six.tgz"
                , depRequires = mempty
                , depDependencies = mempty
                }
            )
          ]
    }

packageOne :: Dependency
packageOne =
  Dependency
    { dependencyType = NodeJSType
    , dependencyName = "packageOne"
    , dependencyVersion = Just (CEq "1.0.0")
    , dependencyLocations = ["https://example.com/one.tgz"]
    , dependencyEnvironments = Set.fromList [EnvProduction, EnvDevelopment]
    , dependencyTags = Map.empty
    }

packageTwo :: Dependency
packageTwo =
  Dependency
    { dependencyType = NodeJSType
    , dependencyName = "packageTwo"
    , dependencyVersion = Just (CEq "2.0.0")
    , dependencyLocations = ["https://example.com/two.tgz"]
    , dependencyEnvironments = Set.singleton EnvDevelopment
    , dependencyTags = Map.empty
    }

packageThree :: Dependency
packageThree =
  Dependency
    { dependencyType = NodeJSType
    , dependencyName = "packageThree"
    , dependencyVersion = Just (CEq "3.0.0")
    , dependencyLocations = ["https://example.com/three.tgz"]
    , dependencyEnvironments = Set.singleton EnvDevelopment
    , dependencyTags = Map.empty
    }

packageFive :: Dependency
packageFive =
  Dependency
    { dependencyType = NodeJSType
    , dependencyName = "packageFive"
    , dependencyVersion = Just (CEq "5.0.0")
    , dependencyLocations = ["https://example.com/five.tgz"]
    , dependencyEnvironments = Set.singleton EnvDevelopment
    , dependencyTags = Map.empty
    }

packageSix :: Dependency
packageSix =
  Dependency
    { dependencyType = NodeJSType
    , dependencyName = "packageSix"
    , dependencyVersion = Just (CEq "6.0.0")
    , dependencyLocations = ["https://example.com/six.tgz"]
    , dependencyEnvironments = Set.singleton EnvDevelopment
    , dependencyTags = Map.empty
    }

packageSeven :: Dependency
packageSeven =
  Dependency
    { dependencyType = NodeJSType
    , dependencyName = "packageSeven"
    , dependencyVersion = Just (CEq "7.0.0")
    , dependencyLocations = ["https://example.com/seven.tgz"]
    , dependencyEnvironments = Set.singleton EnvProduction
    , dependencyTags = Map.empty
    }

argparseDirect :: Dependency
argparseDirect =
  Dependency
    { dependencyType = NodeJSType
    , dependencyName = "argparse"
    , dependencyVersion = Just $ CEq "1.0.10"
    , dependencyLocations = ["https://registry.npmjs.org/argparse/-/argparse-1.0.10.tgz"]
    , dependencyEnvironments = Set.singleton EnvProduction
    , dependencyTags = mempty
    }

argparseDeep :: Dependency
argparseDeep =
  Dependency
    { dependencyType = NodeJSType
    , dependencyName = "argparse"
    , dependencyVersion = Just $ CEq "2.0.1"
    , dependencyLocations = ["https://registry.npmjs.org/argparse/-/argparse-2.0.1.tgz"]
    , dependencyEnvironments = Set.singleton EnvProduction
    , dependencyTags = mempty
    }

jsyaml :: Dependency
jsyaml =
  Dependency
    { dependencyType = NodeJSType
    , dependencyName = "js-yaml"
    , dependencyVersion = Just $ CEq "4.1.0"
    , dependencyLocations = ["https://registry.npmjs.org/js-yaml/-/js-yaml-4.1.0.tgz"]
    , dependencyEnvironments = Set.singleton EnvProduction
    , dependencyTags = mempty
    }

sprintf :: Dependency
sprintf =
  Dependency
    { dependencyType = NodeJSType
    , dependencyName = "sprintf-js"
    , dependencyVersion = Just $ CEq "1.0.3"
    , dependencyLocations = ["https://registry.npmjs.org/sprintf-js/-/sprintf-js-1.0.3.tgz"]
    , dependencyEnvironments = Set.singleton EnvProduction
    , dependencyTags = mempty
    }

async :: Dependency
async =
  Dependency
    { dependencyType = NodeJSType
    , dependencyName = "async"
    , dependencyVersion = Just $ CEq "3.2.3"
    , dependencyLocations = ["https://registry.npmjs.org/async/-/async-3.2.3.tgz"]
    , dependencyEnvironments = Set.singleton EnvProduction
    , dependencyTags = mempty
    }

mustache :: Dependency
mustache =
  Dependency
    { dependencyType = NodeJSType
    , dependencyName = "mustache"
    , dependencyVersion = Just $ CEq "2.3.2"
    , dependencyLocations = ["https://registry.npmjs.org/mustache/-/mustache-2.3.2.tgz"]
    , dependencyEnvironments = Set.singleton EnvProduction
    , dependencyTags = mempty
    }

winston :: Dependency
winston =
  Dependency
    { dependencyType = NodeJSType
    , dependencyName = "winston"
    , dependencyVersion = Just $ CEq "3.6.0"
    , dependencyLocations = ["https://registry.npmjs.org/winston/-/winston-3.6.0.tgz"]
    , dependencyEnvironments = Set.singleton EnvProduction
    , dependencyTags = mempty
    }

winstonMail :: Dependency
winstonMail =
  Dependency
    { dependencyType = NodeJSType
    , dependencyName = "winston-mail"
    , dependencyVersion = Just $ CEq "2.0.0"
    , dependencyLocations = ["https://registry.npmjs.org/winston-mail/-/winston-mail-2.0.0.tgz"]
    , dependencyEnvironments = Set.singleton EnvProduction
    , dependencyTags = mempty
    }

underscore :: Dependency
underscore =
  Dependency
    { dependencyType = NodeJSType
    , dependencyName = "underscore"
    , dependencyVersion = Just $ CEq "1.13.2"
    , dependencyLocations = ["https://registry.npmjs.org/underscore/-/underscore-1.13.2.tgz"]
    , dependencyEnvironments = Set.singleton EnvProduction
    , dependencyTags = mempty
    }

expressSession :: Dependency
expressSession =
  Dependency
    { dependencyType = NodeJSType
    , dependencyName = "express-session"
    , dependencyVersion = Just $ CEq "1.17.3"
    , dependencyLocations = ["https://registry.npmjs.org/express-session/-/express-session-1.17.3.tgz"]
    , dependencyEnvironments = Set.singleton EnvProduction
    , dependencyTags = mempty
    }

debug :: Dependency
debug =
  Dependency
    { dependencyType = NodeJSType
    , dependencyName = "debug"
    , dependencyVersion = Just $ CEq "2.6.9"
    , dependencyLocations = ["https://registry.npmjs.org/debug/-/debug-2.6.9.tgz"]
    , dependencyEnvironments = Set.singleton EnvProduction
    , dependencyTags = mempty
    }

ms :: Dependency
ms =
  Dependency
    { dependencyType = NodeJSType
    , dependencyName = "ms"
    , dependencyVersion = Just $ CEq "2.0.0"
    , dependencyLocations = ["https://registry.npmjs.org/ms/-/ms-2.0.0.tgz"]
    , dependencyEnvironments = Set.singleton EnvProduction
    , dependencyTags = mempty
    }

log4js :: Dependency
log4js =
  Dependency
    { dependencyType = NodeJSType
    , dependencyName = "log4js"
    , dependencyVersion = Just $ CEq "6.7.0"
    , dependencyLocations = ["https://registry.npmjs.org/log4js/-/log4js-6.7.0.tgz"]
    , dependencyEnvironments = Set.singleton EnvProduction
    , dependencyTags = mempty
    }

debug' :: Dependency
debug' = debug{dependencyVersion = Just $ CEq "4.3.4", dependencyLocations = ["https://registry.npmjs.org/debug/-/debug-4.3.4.tgz"]}

ms' :: Dependency
ms' = ms{dependencyVersion = Just $ CEq "2.1.2", dependencyLocations = ["https://registry.npmjs.org/ms/-/ms-2.1.2.tgz"]}

mockLockWithWorkspacePkgs :: PkgLockJson
mockLockWithWorkspacePkgs =
  PkgLockJson
    { lockPackages = Map.empty
    , lockDependencies =
        Map.fromList
          [
            ( "packageOne"
            , PkgLockDependency
                { depVersion = "1.0.0"
                , depDev = False
                , depResolved = NpmResolved $ Just "https://foo.com"
                , depRequires = Map.empty
                , depDependencies = Map.empty
                }
            )
          ]
    }

packageLockWorkspaceSpec :: Spec
packageLockWorkspaceSpec =
  describe "package-lock.json workspace behavior" $ do
    it "should exclude workspace packages from dep graph by name" $ do
      let g = buildGraph mockLockWithWorkspacePkgs Set.empty $ WorkspacePackageNames (Set.singleton "packageOne")
      g `shouldBe` Graphing.empty

buildGraphSpec :: Path Abs Dir -> Spec
buildGraphSpec testDir =
  describe "buildGraph" $ do
    let buildGraph' inp directSet = buildGraph inp directSet $ WorkspacePackageNames Set.empty
    it "should produce expected output" $ do
      let graph = buildGraph' mockInput (Set.fromList ["packageOne", "packageThree", "packageFive"])
      expectDeps [packageOne, packageTwo, packageThree, packageFive, packageSix, packageSeven] graph
      expectDirect [packageOne, packageThree, packageFive] graph
      expectEdges
        [ (packageOne, packageTwo)
        , (packageOne, packageSeven)
        , (packageTwo, packageThree)
        , (packageThree, packageOne)
        , (packageFive, packageSix)
        ]
        graph

    it' "should process nested dependencies" $ do
      parsed <- readContentsJson (testDir </> $(mkRelFile "nested-deps.json"))
      let graph = buildGraph' parsed (Set.fromList ["argparse", "js-yaml", "sprintf-js"])
      expectDeps' [argparseDeep, argparseDirect, jsyaml, sprintf] graph
      expectDirect' [argparseDirect, jsyaml, sprintf] graph
      expectEdges'
        [ (jsyaml, argparseDeep)
        , (argparseDirect, sprintf)
        ]
        graph

    it' "should process nested sibling dependencies" $ do
      parsed <- readContentsJson (testDir </> $(mkRelFile "sibling-nested-deps.json"))
      let graph = buildGraph' parsed (Set.fromList ["express-session", "log4js"])
      expectDeps' [expressSession, log4js, debug, ms, debug', ms'] graph
      expectDirect' [expressSession, log4js] graph
      expectEdges'
        [ (expressSession, debug)
        , (debug, ms)
        , (log4js, debug')
        , (debug', ms')
        ]
        graph

    it' "Should process peer dependencies" $ do
      -- I stripped this file down manually to have a smaller example to test
      -- `npm` would generate a much more complicated package-lock.json
      parsed <- readContentsJson $ testDir </> $(mkRelFile "peerdeps-package-json.lock")
      -- Top-level peerDependencies are treated just like direct
      -- dependencies. For this test "winston-mail" is a top-level peer
      -- dependency and "underscore" is a regular top-level dependency.
      let graph = buildGraph' parsed (Set.fromList ["winston-mail", "underscore"])
      expectDeps' [async, mustache, winston, winstonMail, underscore] graph
      expectDirect' [winstonMail, underscore] graph
      expectEdges'
        [ (winstonMail, mustache)
        , (winstonMail, winston)
        , (winston, async)
        ]
        graph

    it "label required deps as 'EnvDevelopment' if the parent is dev" $ do
      let graph = buildGraph' mockRequiredMissingDep (Set.singleton "packageThree")
      expectDep mockDevRequireMissingDependency graph

    it "Should process namespaced peer dependencies" $ do
      let graph = buildGraph' mockNameSpacedPeerDepLock Set.empty
      expectEdges [(mockNSPeerDepPackageOne, mockNSPeerDepPackageTwo)] graph

packageLockParseSpec :: Path Abs Dir -> Spec
packageLockParseSpec testDir =
  describe "parsing package-json.lock" $ do
    it' "Should ignore \"resolved\": <bool> in package-lock.json" $ do
      let packageLock = testDir </> $(mkRelFile "boolean-resolved-package-lock.json")
      PkgLockJson{lockDependencies = packageDependencies} <- readContentsJson packageLock
      let foo = unNpmResolved . depResolved =<< Map.lookup "foo" packageDependencies
      foo `shouldBe'` Nothing

    it' "Should parse \"resolved\": <string> in package-lock.json" $ do
      let packageLock = testDir </> $(mkRelFile "string-resolved-package-lock.json")
      PkgLockJson{lockDependencies = packageDependencies} <- readContentsJson packageLock
      let foo = unNpmResolved . depResolved =<< Map.lookup "foo" packageDependencies
      foo `shouldBe'` Just "https://bar.npmjs.org/foo/-/foo-1.0.0.tgz"

    it' "Should parse dependency with no \"resolved\" key in package-lock.json" $ do
      let packageLock = testDir </> $(mkRelFile "absent-resolved-package-lock.json")
      PkgLockJson{lockDependencies = packageDependencies} <- readContentsJson packageLock
      let foo = unNpmResolved . depResolved =<< Map.lookup "foo" packageDependencies
      foo `shouldBe'` Nothing

    it' "Should parse a zero-dependency package-lock.json with no \"dependencies\" key" $ do
      let packageLock = testDir </> $(mkRelFile "no-dependencies-package-lock.json")
      PkgLockJson{lockDependencies = packageDependencies} <- readContentsJson packageLock
      packageDependencies `shouldBe'` Map.empty

    -- Lockfiles annotated with string entries such as `"_comment": "..."`, which npm reads
    -- fine, used to fail with `parsing PkgLockDependency failed, expected Object, but
    -- encountered String`.
    it' "Should skip non-object entries in \"dependencies\" of a package-lock.json" $ do
      let packageLock = testDir </> $(mkRelFile "comment-entry-package-lock.json")
      PkgLockJson{lockDependencies = packageDependencies} <- readContentsJson packageLock
      let bar = lockEntry "2.0.0" False (Just "https://bar.npmjs.org/bar/-/bar-2.0.0.tgz") Map.empty
          foo = (lockEntry "1.0.0" False (Just "https://bar.npmjs.org/foo/-/foo-1.0.0.tgz") (Map.fromList [("bar", "^2.0.0")])){depDependencies = Map.fromList [("bar", bar)]}
      packageDependencies `shouldBe'` Map.fromList [("foo", foo)]

    -- Skipping the non-object entries must not cost a genuine error its path.
    it "keeps the dependencies component in the error path of a malformed entry" $ do
      let malformedTopLevel = "{\"dependencies\": {\"foo\": {\"version\": 42}}}"
          malformedNested = "{\"dependencies\": {\"foo\": {\"version\": \"1.0.0\", \"dependencies\": {\"bar\": {\"version\": 42}}}}}"
      (eitherDecodeStrict malformedTopLevel :: Either String PkgLockJson) `shouldSatisfy` errorAt "$.dependencies.foo.version"
      (eitherDecodeStrict malformedNested :: Either String PkgLockJson) `shouldSatisfy` errorAt "$.dependencies.foo.dependencies.bar.version"

-- Whether a decode failed with an error at exactly this JSON path.
errorAt :: String -> Either String a -> Bool
errorAt path = either (("Error in " <> path <> ":") `isPrefixOf`) (const False)

-- A lockfile entry with no nested `dependencies`.
lockEntry :: Text -> Bool -> Maybe Text -> Map Text Text -> PkgLockDependency
lockEntry version dev resolved requires = PkgLockDependency version dev (NpmResolved resolved) requires Map.empty

-- A registry dependency pinned to one version, located at its tarball.
registryDep :: Text -> Text -> Text -> DepEnvironment -> Dependency
registryDep name version tarball env = Dependency NodeJSType name (Just $ CEq version) [tarball] (Set.singleton env) Map.empty

-- npm records a dependency installed under an alias (`"string-width-cjs": "npm:string-width@^4.2.0"`
-- in package.json) under the alias as its key, with the installed package in `version`. `cliui`
-- requires the alias and `wrap-ansi` the package itself, which npm installs once. Peer
-- dependencies are recorded in `packages` under the alias key.
mockAliasLock :: PkgLockJson
mockAliasLock =
  PkgLockJson
    { lockPackages = Map.singleton "node_modules/react-dom-18" (PkgLockPackage (Map.singleton "react" "^18.2.0") Nothing)
    , lockDependencies =
        Map.fromList
          [ ("cliui", lockEntry "8.0.1" False (Just "https://registry.npmjs.org/cliui/-/cliui-8.0.1.tgz") (Map.singleton "string-width-cjs" "npm:string-width@^4.2.0"))
          , ("wrap-ansi", lockEntry "7.0.0" False (Just "https://registry.npmjs.org/wrap-ansi/-/wrap-ansi-7.0.0.tgz") (Map.singleton "string-width" "^4.1.0"))
          , ("string-width-cjs", lockEntry "npm:string-width@4.2.3" False (Just "https://registry.npmjs.org/string-width/-/string-width-4.2.3.tgz") Map.empty)
          , ("string-width", lockEntry "4.2.3" False (Just "https://registry.npmjs.org/string-width/-/string-width-4.2.3.tgz") Map.empty)
          , ("react-types", lockEntry "npm:@types/react@16.14.0" True (Just "https://registry.npmjs.org/@types/react/-/react-16.14.0.tgz") Map.empty)
          , ("react-dom-18", lockEntry "npm:react-dom@18.2.0" False (Just "https://registry.npmjs.org/react-dom/-/react-dom-18.2.0.tgz") Map.empty)
          , ("react", lockEntry "18.2.0" False (Just "https://registry.npmjs.org/react/-/react-18.2.0.tgz") Map.empty)
          ]
    }

cliui :: Dependency
cliui = registryDep "cliui" "8.0.1" "https://registry.npmjs.org/cliui/-/cliui-8.0.1.tgz" EnvProduction

wrapAnsi :: Dependency
wrapAnsi = registryDep "wrap-ansi" "7.0.0" "https://registry.npmjs.org/wrap-ansi/-/wrap-ansi-7.0.0.tgz" EnvProduction

stringWidth :: Dependency
stringWidth = registryDep "string-width" "4.2.3" "https://registry.npmjs.org/string-width/-/string-width-4.2.3.tgz" EnvProduction

typesReact :: Dependency
typesReact = registryDep "@types/react" "16.14.0" "https://registry.npmjs.org/@types/react/-/react-16.14.0.tgz" EnvDevelopment

reactDom :: Dependency
reactDom = registryDep "react-dom" "18.2.0" "https://registry.npmjs.org/react-dom/-/react-dom-18.2.0.tgz" EnvProduction

react :: Dependency
react = registryDep "react" "18.2.0" "https://registry.npmjs.org/react/-/react-18.2.0.tgz" EnvProduction

packageLockAliasSpec :: Spec
packageLockAliasSpec =
  describe "package-lock.json npm aliases" $ do
    it "reports an alias under the aliased package's name and version" $ do
      let graph = buildGraph mockAliasLock (Set.fromList ["cliui", "wrap-ansi", "string-width-cjs", "react-types", "react-dom-18"]) (WorkspacePackageNames Set.empty)
      expectDeps [cliui, wrapAnsi, stringWidth, typesReact, reactDom, react] graph
      expectDirect [cliui, wrapAnsi, stringWidth, typesReact, reactDom] graph
      expectEdges [(cliui, stringWidth), (wrapAnsi, stringWidth), (reactDom, react)] graph

spec :: Spec
spec = do
  curdir <- runIO getCurrentDir
  let testDir = curdir </> $(mkRelDir "test/Node/testdata")

  buildGraphSpec testDir
  packageLockParseSpec testDir
  packageLockWorkspaceSpec
  packageLockAliasSpec
