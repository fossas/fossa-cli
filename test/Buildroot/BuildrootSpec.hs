module Buildroot.BuildrootSpec (
  spec,
) where

import Strategy.Buildroot (parseBuildrootRelease)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec =
  describe "parseBuildrootRelease" $ do
    it "reads the release from the .config header" $
      parseBuildrootRelease "#\n# Automatically generated file; DO NOT EDIT.\n# Buildroot 2025.02.18 Configuration\n#\nBR2_HAVE_DOT_CONFIG=y\n"
        `shouldBe` Just "2025.02.18"

    it "accepts a header on the first line" $
      parseBuildrootRelease "# Buildroot 2024.02-rc1 Configuration\n" `shouldBe` Just "2024.02-rc1"

    it "rejects other Kconfig configs" $ do
      parseBuildrootRelease "#\n# Automatically generated file; DO NOT EDIT.\n# Linux/x86 6.12.27 Kernel Configuration\n#\n" `shouldBe` Nothing
      parseBuildrootRelease "" `shouldBe` Nothing

    it "rejects a header with no release" $
      parseBuildrootRelease "# Buildroot  Configuration\n" `shouldBe` Nothing

    it "only looks at the start of the file" $
      parseBuildrootRelease (mconcat (replicate 10 "BR2_FOO=y\n") <> "# Buildroot 2025.02.18 Configuration\n") `shouldBe` Nothing
