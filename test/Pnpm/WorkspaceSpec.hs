module Pnpm.WorkspaceSpec (
  spec,
) where

import Data.Bifunctor (first)
import Data.Glob (unsafeGlobRel)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Data.Yaml qualified as Yaml
import Strategy.Node.Pnpm.Workspace (PnpmWorkspace (..))
import Test.Hspec (Spec, describe, it, shouldBe)

decodeWorkspace :: Text -> Either String PnpmWorkspace
decodeWorkspace = first show . Yaml.decodeEither' . encodeUtf8

spec :: Spec
spec = describe "pnpm-workspace.yaml" $ do
  it "keeps every packages entry in file order, negations included" $
    decodeWorkspace "packages:\n  - packages/**\n  - \"!**/test/**\"\n  - apps/*\n"
      `shouldBe` Right (PnpmWorkspace [unsafeGlobRel "packages/**", unsafeGlobRel "!**/test/**", unsafeGlobRel "apps/*"])

  it "reads a file without a packages key as a workspace with no members" $
    decodeWorkspace "catalog:\n  left-pad: ^1.3.0\n"
      `shouldBe` Right (PnpmWorkspace [])
