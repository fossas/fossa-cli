module Buildroot.ShowInfoSpec (
  spec,
) where

import Data.Aeson (eitherDecodeFileStrict')
import Data.Foldable (traverse_)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import DepTypes (
  DepEnvironment (EnvDevelopment, EnvProduction),
  DepType (BuildrootType),
  Dependency (..),
  VerConstraint (CEq),
 )
import GraphUtil (expectDirect, expectEdge)
import Graphing (Graphing)
import Graphing qualified
import Srclib.Converter (toLocator)
import Srclib.Types (Locator (Locator))
import Strategy.Buildroot.ShowInfo (
  BuildrootRelease (BuildrootRelease),
  PackageType (HostPackage, RootfsPackage, TargetPackage),
  ShowInfo (..),
  ShowInfoEntry (..),
  buildGraph,
 )
import Test.Hspec (Spec, describe, expectationFailure, it, runIO, shouldBe, shouldMatchList, shouldNotContain, shouldSatisfy)

release :: BuildrootRelease
release = BuildrootRelease "2025.02.18"

mkDep :: DepEnvironment -> Text -> Text -> Dependency
mkDep env name version =
  Dependency
    { dependencyType = BuildrootType
    , dependencyName = name
    , dependencyVersion = Just (CEq version)
    , dependencyLocations = []
    , dependencyEnvironments = Set.singleton env
    , dependencyTags = Map.empty
    }

target :: Text -> Text -> Dependency
target = mkDep EnvProduction

host :: Text -> Text -> Dependency
host = mkDep EnvDevelopment

spec :: Spec
spec = do
  parsed <- runIO $ eitherDecodeFileStrict' "test/Buildroot/testdata/show-info.json"

  describe "show-info parsing" $ do
    it "parses target, host, virtual and rootfs entries" $
      case parsed of
        Left err -> expectationFailure err
        Right (ShowInfo entries) -> do
          Map.size entries `shouldBe` 51
          Map.lookup "libcurl" entries
            `shouldBe` Just
              ShowInfoEntry
                { entryType = TargetPackage
                , entryVirtual = False
                , entryVersion = Just "8.22.0"
                , entryDependencies = ["host-pkgconf", "host-skeleton", "openssl", "skeleton", "toolchain", "zlib"]
                , entryProvides = []
                }
          Map.lookup "libopenssl" entries
            `shouldBe` Just
              ShowInfoEntry
                { entryType = TargetPackage
                , entryVirtual = False
                , entryVersion = Just "3.5.8"
                , entryDependencies = ["host-skeleton", "skeleton", "toolchain", "zlib"]
                , entryProvides = ["openssl"]
                }
          Map.lookup "host-skeleton" entries
            `shouldBe` Just
              ShowInfoEntry
                { entryType = HostPackage
                , entryVirtual = False
                , entryVersion = Just ""
                , entryDependencies = []
                , entryProvides = []
                }
          Map.lookup "toolchain" entries
            `shouldBe` Just
              ShowInfoEntry
                { entryType = TargetPackage
                , entryVirtual = True
                , entryVersion = Nothing
                , entryDependencies = ["host-skeleton", "skeleton", "toolchain-buildroot"]
                , entryProvides = []
                }
          Map.lookup "rootfs-ext2" entries
            `shouldBe` Just
              ShowInfoEntry
                { entryType = RootfsPackage
                , entryVirtual = False
                , entryVersion = Nothing
                , entryDependencies = ["host-e2fsprogs", "rootfs-common"]
                , entryProvides = []
                }

  describe "buildGraph" $ do
    let graph = either (const Graphing.empty) (buildGraph release) parsed
        names = map dependencyName (Graphing.vertexList graph)

    it "reports every non-virtual target and host package exactly once" $ do
      length names `shouldBe` 43
      names `shouldSatisfy` ("acme-hello" `elem`)
      names `shouldSatisfy` ("host-gcc-final" `elem`)

    it "drops virtual packages and rootfs entries" $ do
      names `shouldNotContain` ["openssl"]
      names `shouldNotContain` ["zlib"]
      names `shouldNotContain` ["skeleton"]
      names `shouldNotContain` ["toolchain"]
      names `shouldNotContain` ["toolchain-buildroot"]
      names `shouldNotContain` ["host-zlib"]
      names `shouldNotContain` ["rootfs-ext2"]
      names `shouldNotContain` ["rootfs-common"]

    it "marks packages nothing depends on as direct" $
      expectDirect
        [ target "acme-hello" "2025.02.18#1.4.2"
        , target "busybox" "2025.02.18#1.37.0"
        , target "dropbear" "2025.02.18#2026.93"
        , target "gcc-final" "2025.02.18#13.4.0"
        , target "ifupdown-scripts" "2025.02.18"
        , target "initscripts" "2025.02.18"
        , target "libcurl" "2025.02.18#8.22.0"
        , target "linux" "2025.02.18#6.12.27"
        , target "urandom-scripts" "2025.02.18"
        , host "host-e2fsprogs" "2025.02.18#1.47.2"
        , host "host-fakeroot" "2025.02.18#1.36"
        , host "host-makedevs" "2025.02.18"
        , host "host-patchelf" "2025.02.18#0.13"
        ]
        graph

    it "rewires dependencies on virtual packages to their providers" $
      traverse_
        (uncurry (expectEdge graph))
        [ (target "libcurl" "2025.02.18#8.22.0", target "libopenssl" "2025.02.18#3.5.8")
        , (target "libcurl" "2025.02.18#8.22.0", target "libzlib" "2025.02.18#1.3.2")
        , (target "libcurl" "2025.02.18#8.22.0", target "skeleton-init-sysv" "2025.02.18")
        , (target "libcurl" "2025.02.18#8.22.0", host "host-pkgconf" "2025.02.18#2.3.0")
        , (target "libcurl" "2025.02.18#8.22.0", host "host-skeleton" "2025.02.18")
        , (target "acme-hello" "2025.02.18#1.4.2", target "libzlib" "2025.02.18#1.3.2")
        , (target "gcc-final" "2025.02.18#13.4.0", host "host-gcc-final" "2025.02.18#13.4.0")
        , (host "host-gcc-final" "2025.02.18#13.4.0", target "glibc" "2025.02.18#2.41-161-g5dd252cf1d113644b3679f5a158e9ef20217865e")
        , (target "glibc" "2025.02.18#2.41-161-g5dd252cf1d113644b3679f5a158e9ef20217865e", target "linux-headers" "2025.02.18#6.12.27")
        , (target "skeleton-init-sysv" "2025.02.18", target "skeleton-init-common" "2025.02.18")
        , (host "host-util-linux" "2025.02.18#2.40.4", host "host-libzlib" "2025.02.18#1.3.2")
        ]

    it "finds providers without the provides field" $
      case parsed of
        Left err -> expectationFailure err
        Right (ShowInfo entries) -> do
          let legacy = buildGraph release . ShowInfo $ Map.map (\entry -> entry{entryProvides = []}) entries
          expectEdge legacy (target "libcurl" "2025.02.18#8.22.0") (target "libopenssl" "2025.02.18#3.5.8")
          legacy `shouldBe` graph

    it "drops edges to virtual packages that nothing provides" $ do
      let childrenOf name = [dependencyName child | (parent, child) <- Graphing.edgesList graph, dependencyName parent == name]
      childrenOf "libcurl" `shouldMatchList` ["host-pkgconf", "host-skeleton", "libopenssl", "libzlib", "skeleton-init-sysv"]
      childrenOf "host-elfutils" `shouldMatchList` ["host-autoconf", "host-automake", "host-bzip2", "host-libtool", "host-libzlib", "host-pkgconf", "host-skeleton", "host-xz", "host-zstd"]

    it "uses the bare Buildroot release as the revision of packages without a version" $ do
      let versionOf name = [dependencyVersion dep | dep <- Graphing.vertexList graph, dependencyName dep == name]
      versionOf "initscripts" `shouldBe` [Just (CEq "2025.02.18")]
      versionOf "host-skeleton" `shouldBe` [Just (CEq "2025.02.18")]
      versionOf "linux" `shouldBe` [Just (CEq "2025.02.18#6.12.27")]

    it "puts the Buildroot release in the locator revision" $
      map toLocator (Graphing.vertexList graph)
        `shouldSatisfy` (Locator "buildroot" "busybox" (Just "2025.02.18#1.37.0") `elem`)

    it "builds an empty graph from empty show-info" $
      Graphing.vertexList (buildGraph release (ShowInfo Map.empty) :: Graphing Dependency) `shouldBe` []
