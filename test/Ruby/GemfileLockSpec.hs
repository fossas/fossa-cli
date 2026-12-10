{-# LANGUAGE TemplateHaskell #-}

module Ruby.GemfileLockSpec (
  spec,
) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as TIO
import DepTypes
import GraphUtil
import Graphing qualified
import Path (mkRelFile, (</>))
import Path.IO (getCurrentDir)
import Srclib.Converter (toSourceUnit)
import Srclib.Types (Locator (..), SourceUnit (sourceUnitBuild), SourceUnitBuild (buildDependencies, buildImports), SourceUnitDependency (sourceDepLocator))
import Strategy.Ruby.GemfileLock
import Test.Effect (it', shouldBe')
import Test.Hspec qualified as T
import Text.Megaparsec
import Types (DiscoveredProjectType (BundlerProjectType), GraphBreadth (Complete))

dependencyOne :: Dependency
dependencyOne =
  Dependency
    { dependencyType = GitType
    , dependencyName = "url-for-dep-one"
    , dependencyVersion = Just (CEq "12345")
    , dependencyLocations = ["url-for-dep-one@12345"]
    , dependencyEnvironments = mempty
    , dependencyTags = Map.empty
    }

dependencyTwo :: Dependency
dependencyTwo =
  Dependency
    { dependencyType = GemType
    , dependencyName = "dep-two"
    , dependencyVersion = Just (CEq "2.0.0")
    , dependencyLocations = ["remote"]
    , dependencyEnvironments = mempty
    , dependencyTags = Map.empty
    }

dependencyThree :: Dependency
dependencyThree =
  Dependency
    { dependencyType = GemType
    , dependencyName = "dep-three"
    , dependencyVersion = Just (CEq "3.0.0")
    , dependencyLocations = ["remote"]
    , dependencyEnvironments = mempty
    , dependencyTags = Map.empty
    }

gitSection :: Section
gitSection =
  GitSection
    "url-for-dep-one"
    (Just "12345")
    (Just "branch")
    [ Spec
        { specVersion = "1.0.0"
        , specName = "dep-one"
        , specDeps =
            [ SpecDep{depName = "dep-three"}
            , SpecDep{depName = "dep-two"}
            ]
        }
    ]

gemSection :: Section
gemSection =
  GemSection
    (Just "remote")
    [ Spec
        { specVersion = "2.0.0"
        , specName = "dep-two"
        , specDeps = [SpecDep{depName = "dep-three"}]
        }
    , Spec
        { specVersion = "3.0.0"
        , specName = "dep-three"
        , specDeps = []
        }
    ]

dependencySection :: Section
dependencySection =
  DependencySection
    [ DirectDep{directName = "dep-one"}
    , DirectDep{directName = "dep-two"}
    ]

gemfileLockSection :: [Section]
gemfileLockSection = [gitSection, gemSection, dependencySection]

-- | The rows that Bundler 4.1.0 prints for test/Ruby/testdata/override, whose
-- Gemfile.lock @bundle _4.1.0_ lock@ wrote. Copied from:
--
-- > ruby -e 'gem "bundler", "4.1.0"; require "bundler"
-- >   Bundler::LockfileParser.new(File.read("Gemfile.lock")).specs.each { |s|
-- >     puts [s.name, s.platform.to_s == "ruby" ? s.version.to_s : "#{s.version}-#{s.platform}"].join("\t") }'
--
-- The Gemfile overrides away terminal-table's unicode-display_width with
-- colorize and kramdown-parser-gfm's kramdown with nothing.
bundlerOverrideSpecs :: [(Text, Text)]
bundlerOverrideSpecs =
  [ ("colorize", "1.1.0")
  , ("ffi", "1.17.4")
  , ("ffi", "1.17.4-aarch64-linux-gnu")
  , ("ffi", "1.17.4-aarch64-linux-musl")
  , ("ffi", "1.17.4-arm-linux-gnu")
  , ("ffi", "1.17.4-arm-linux-musl")
  , ("ffi", "1.17.4-arm64-darwin")
  , ("ffi", "1.17.4-x86-linux-gnu")
  , ("ffi", "1.17.4-x86-linux-musl")
  , ("ffi", "1.17.4-x86_64-darwin")
  , ("ffi", "1.17.4-x86_64-linux-gnu")
  , ("ffi", "1.17.4-x86_64-linux-musl")
  , ("kramdown-parser-gfm", "1.1.0")
  , ("localgem", "0.1.0")
  , ("terminal-table", "3.0.2")
  ]

-- | Rows in the form Bundler::Override#to_lock writes at Bundler 4.1.0.
overridesLock :: Text
overridesLock =
  Text.unlines
    [ "OVERRIDES"
    , "  \"em-websocket\", with: nil, in: \"jekyll\""
    , "  \"grpc\", with: \"grpc-lite\", in: \"google-cloud-pubsub\", version: \">= 1.0\""
    , "  \"rack\", version: \"< 3\""
    , "  :all, ruby: :ignore_upper"
    ]

overrideSpec :: T.Spec
overrideSpec =
  T.describe "gemfile lock with Bundler 4.1.0 dependency overrides" $
    it' "reports only the gems Bundler locks a spec for" $ do
      cwd <- getCurrentDir
      graph <- analyze' (cwd </> $(mkRelFile "test/Ruby/testdata/override/Gemfile.lock"))
      let deps = Graphing.vertexList graph
          lockedVersion dep = case dependencyVersion dep of
            Just (CEq v) -> (dependencyName dep, v) `elem` bundlerOverrideSpecs
            _ -> False
      Set.fromList (map dependencyName deps) `shouldBe'` Set.fromList (map fst bundlerOverrideSpecs)
      filter (not . lockedVersion) deps `shouldBe'` []
      -- Bundler::Override.rewrite_dependencies makes terminal-table depend on
      -- colorize, and drops kramdown-parser-gfm's dependency on kramdown.
      Set.fromList (Graphing.edgesList graph)
        `shouldBe'` Set.fromList
          [ (gem "localgem" "0.1.0" "localgem", gem "kramdown-parser-gfm" "1.1.0" "https://rubygems.org/")
          , (gem "terminal-table" "3.0.2" "https://rubygems.org/", gem "colorize" "1.1.0" "https://rubygems.org/")
          ]
  where
    gem :: Text -> Text -> Text -> Dependency
    gem name version remote =
      Dependency
        { dependencyType = GemType
        , dependencyName = name
        , dependencyVersion = Just (CEq version)
        , dependencyLocations = [remote]
        , dependencyEnvironments = mempty
        , dependencyTags = Map.empty
        }

-- | The rows that Bundler 4.1.0 prints for
-- test/Ruby/testdata/unlocked-dependencies, whose Gemfile.lock
-- @bundle _4.1.0_ lock@ wrote, copied from the same command as
-- 'bundlerOverrideSpecs'. The Gemfile names @bundler@, which gets no spec row,
-- @wdm@ for Windows only, which gets no spec row on the locked platforms, and
-- pluginsourcegem from a PLUGIN SOURCE, which depends on rack.
bundlerUnlockedSpecs :: [(Text, Text)]
bundlerUnlockedSpecs =
  [ ("bundler-source-mpath", "1.0")
  , ("pluginsourcegem", "0.1.0")
  , ("rack", "3.1.8")
  , ("rake", "13.4.2")
  ]

-- | The DEPENDENCIES of test/Ruby/testdata/unlocked-dependencies that have a
-- spec row.
bundlerUnlockedDirects :: [(Text, Text)]
bundlerUnlockedDirects =
  [ ("bundler-source-mpath", "1.0")
  , ("pluginsourcegem", "0.1.0")
  , ("rake", "13.4.2")
  ]

unlockedDependenciesSpec :: T.Spec
unlockedDependenciesSpec =
  T.describe "gemfile lock with DEPENDENCIES rows that have no spec row" $
    it' "reports only the gems Bundler locks a spec for" $ do
      cwd <- getCurrentDir
      graph <- analyze' (cwd </> $(mkRelFile "test/Ruby/testdata/unlocked-dependencies/Gemfile.lock"))
      let sourceUnitBuild' = sourceUnitBuild (toSourceUnit False "Gemfile.lock" graph BundlerProjectType Complete [])
          gem (name, version) = Locator{locatorFetcher = "gem", locatorProject = name, locatorRevision = Just version}
      fmap (Set.fromList . map sourceDepLocator . buildDependencies) sourceUnitBuild'
        `shouldBe'` Just (Set.fromList (map gem bundlerUnlockedSpecs))
      fmap (Set.fromList . buildImports) sourceUnitBuild'
        `shouldBe'` Just (Set.fromList (map gem bundlerUnlockedDirects))

-- | test/Ruby/testdata/no-remote/Gemfile has no @source@, so
-- @bundle _4.1.0_ lock --local@ wrote a GEM section with no @remote:@ row.
-- Bundler 4.1.0 still locks rake 13.1.0 from it.
noRemoteSpec :: T.Spec
noRemoteSpec =
  T.describe "gemfile lock with a GEM section that has no remote" $
    it' "reports the gems of that section" $ do
      cwd <- getCurrentDir
      graph <- analyze' (cwd </> $(mkRelFile "test/Ruby/testdata/no-remote/Gemfile.lock"))
      map (\dep -> (dependencyName dep, dependencyVersion dep)) (Graphing.directList graph)
        `shouldBe'` [("rake", Just (CEq "13.1.0"))]

-- | A GEM section with no @specs:@ row doesn't parse, so its lines fall
-- through to 'UnknownSection'.
unparsedGemSection :: Text
unparsedGemSection =
  Text.unlines
    [ "GEM"
    , "  remote: https://rubygems.org/"
    , ""
    , "DEPENDENCIES"
    , "  rake"
    ]

unparsedSpec :: T.Spec
unparsedSpec =
  T.describe "unparsedSourceSections" $ do
    T.it "finds a source section that failed to parse" $
      fmap unparsedSourceSections (runParser findSections "" unparsedGemSection)
        `T.shouldBe` Right ["GEM"]
    T.it "finds nothing when every section parses" $
      fmap unparsedSourceSections (runParser findSections "" overridesLock)
        `T.shouldBe` Right []

spec :: T.Spec
spec = do
  overrideSpec
  unparsedSpec
  unlockedDependenciesSpec
  noRemoteSpec
  gemfileLock <- T.runIO (TIO.readFile "test/Ruby/testdata/gemfileLock")

  T.describe "gemfile lock analyzer" $
    T.it "produces the expected output" $ do
      let graph = buildGraph gemfileLockSection

      expectDeps [dependencyOne, dependencyTwo, dependencyThree] graph
      expectDirect [dependencyOne, dependencyTwo] graph
      expectEdges
        [ (dependencyOne, dependencyTwo)
        , (dependencyOne, dependencyThree)
        , (dependencyTwo, dependencyThree)
        ]
        graph

  T.describe "gemfile lock OVERRIDES parser" $
    T.it "keeps the overrides that rewrite a dependency" $
      runParser findSections "" overridesLock
        `T.shouldBe` Right
          [ OverridesSection
              [ DependencyOverride{overrideTarget = "em-websocket", overrideWith = Nothing, overrideIn = "jekyll"}
              , DependencyOverride{overrideTarget = "grpc", overrideWith = Just "grpc-lite", overrideIn = "google-cloud-pubsub"}
              ]
          ]

  T.describe "gemfile lock parser" $ do
    T.it "parses error messages into an empty list" $ do
      case runParser findSections "" gemfileLock of
        Left _ -> T.expectationFailure "failed to parse"
        Right result -> do
          result `T.shouldContain` [gitSection]
          result `T.shouldContain` [dependencySection]
          result `T.shouldContain` [gemSection]
