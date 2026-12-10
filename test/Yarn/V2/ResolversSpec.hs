module Yarn.V2.ResolversSpec (
  spec,
) where

import Data.Foldable (for_)
import Data.String.Conversion (toString)
import Data.Text (Text)
import Strategy.Node.YarnV2.Lockfile (Locator (Locator))
import Strategy.Node.YarnV2.Resolvers (
  Package (..),
  Resolver (
    resolverLocatorToPackage,
    resolverName,
    resolverSupportsLocator
  ),
  execResolver,
  fileResolver,
  gitResolver,
  jsrResolver,
  libResolver,
  linkResolver,
  npmResolver,
  patchResolver,
  portalResolver,
  resolveLocatorToPackage,
  tarResolver,
  workspaceResolver,
 )
import Test.Effect (it', shouldBe')
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
  testResolver
    workspaceResolver
    [ (Locator Nothing "unused" "workspace:.", WorkspacePackage ".")
    , (Locator Nothing "unused" "workspace:bar", WorkspacePackage "bar")
    , (Locator Nothing "unused" "workspace:../baz", WorkspacePackage "../baz")
    ]

  testResolver
    npmResolver
    [ -- without a scope
      (Locator Nothing "packagename" "npm:1.0.0", NpmPackage Nothing "packagename" "1.0.0")
    , -- with a scope
      (Locator (Just "withscope") "packagename" "npm:1.0.0", NpmPackage (Just "withscope") "packagename" "1.0.0")
    ]

  -- locators from yarn 4.9.0's lockfile for @std/path@jsr:^1.0.8 and my-assert@jsr:@std/assert@^1.0.0
  testResolver
    jsrResolver
    [ (Locator (Just "std") "path" "jsr:1.1.6::__archiveUrl=https%3A%2F%2Fnpm.jsr.io%2F~%2F11%2F%40jsr%2Fstd__path%2F1.1.6.tgz", NpmPackage (Just "jsr") "std__path" "1.1.6")
    , (Locator (Just "std") "assert" "jsr:1.0.19::__archiveUrl=https%3A%2F%2Fnpm.jsr.io%2F~%2F11%2F%40jsr%2Fstd__assert%2F1.0.19.tgz", NpmPackage (Just "jsr") "std__assert" "1.0.19")
    , -- without a scope
      (Locator Nothing "packagename" "jsr:1.0.0", NpmPackage (Just "jsr") "packagename" "1.0.0")
    ]

  testResolver
    gitResolver
    [ (Locator Nothing "unused" "https://example.com/foo.git#commit=abcdef", GitPackage "https://example.com/foo.git" "abcdef")
    , -- a case where there are several keys after #
      (Locator Nothing "unused" "https://example.com/foo.git#branch=something&commit=abcdef&otherkey=somethingelse", GitPackage "https://example.com/foo.git" "abcdef")
    ]

  testResolver
    tarResolver
    [ -- https url, .tar.gz
      (Locator Nothing "unused" "https://link.to/tarball.tar.gz", TarPackage "https://link.to/tarball.tar.gz")
    , -- http url, .tgz
      (Locator Nothing "unused" "http://link.to/tarball.tar.gz", TarPackage "http://link.to/tarball.tar.gz")
    , -- https url, .tgz
      (Locator Nothing "unused" "https://link.to/tarball.tgz", TarPackage "https://link.to/tarball.tgz")
    , -- awkward input
      (Locator Nothing "unused" "https://link.to/tarball..tgz?foo=bar", TarPackage "https://link.to/tarball..tgz?foo=bar")
    ]

  testUnsupportedResolver fileResolver "file:" FilePackage
  testUnsupportedResolver libResolver "lib:" LibPackage
  testUnsupportedResolver linkResolver "link:" LinkPackage
  testUnsupportedResolver portalResolver "portal:" PortalPackage
  testUnsupportedResolver execResolver "exec:" ExecPackage
  testUnsupportedResolver patchResolver "patch:" PatchPackage

  testResolveLocatorToPackage

gitPkgLocator :: Text
gitPkgLocator = "https://gitpkg.now.sh/api/pkg.tgz?url=colorjs%2fcolor-name&commit=0f12d6e6ad4ab04e5cbc26360b759b446b0c6a4e"

testResolveLocatorToPackage :: Spec
testResolveLocatorToPackage =
  describe "resolveLocatorToPackage" $
    it' "Should prefer the tarball to the git resolver in cases where a locator would match both" $ do
      pkg <- resolveLocatorToPackage (Locator Nothing "unused" gitPkgLocator)
      pkg `shouldBe'` (TarPackage gitPkgLocator)

testResolver ::
  Resolver ->
  -- | A list of (locator, expected package resolution) pairs
  [(Locator, Package)] ->
  Spec
testResolver resolver supported =
  describe (toString (resolverName resolver)) $ do
    it "Should work for supported locators" $ do
      for_ supported $ \(locator, result) -> do
        resolverSupportsLocator resolver locator `shouldBe` True
        resolverLocatorToPackage resolver locator `shouldBe` Right result

testUnsupportedResolver ::
  Resolver ->
  -- | Protocol prefix
  Text ->
  -- | Constructor for packages
  (Text -> Package) ->
  Spec
testUnsupportedResolver resolver protocol constructor =
  testResolver
    resolver
    [(Locator Nothing "unused" (protocol <> "somepackage"), constructor "somepackage")]
