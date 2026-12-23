module Bun.WorkspacesSpec (
  spec,
) where

import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Strategy.Node.Bun.Workspaces (PathStyle (Posix), bunListsWorkspace)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | A root package.json's @workspaces@ entries, the directories with a named
-- package.json, and the workspaces that Bun 1.5.0's @bun install@ wrote to
-- bun.lock for that layout on Linux.
data BunCase = BunCase
  { entries :: [Text]
  , directories :: [Text]
  , bunWorkspaces :: [Text]
  }

bunCases :: [BunCase]
bunCases =
  [ BunCase ["packages\\*"] ["packages/a", "packages/b"] ["packages/a", "packages/b"]
  , BunCase [".\\packages\\*"] ["packages/a", "packages/b"] ["packages/a", "packages/b"]
  , BunCase ["\\packages\\*"] ["packages/a", "packages/b"] ["packages/a", "packages/b"]
  , BunCase ["./packages\\*"] ["packages/a"] ["packages/a"]
  , BunCase ["packages\\*\\"] ["packages/a"] ["packages/a"]
  , BunCase ["packages\\**"] ["packages/a", "packages/b/c"] ["packages/a", "packages/b/c"]
  , BunCase ["packages\\a*"] ["packages/ab", "packagesab"] ["packages/ab"]
  , BunCase ["packages\\(x)*"] ["packages/(x)a"] ["packages/(x)a"]
  , BunCase ["packages\\a"] ["packages/a", "packages/b"] ["packages/a"]
  , BunCase ["\\abs\\x"] ["abs/x"] ["abs/x"]
  , BunCase ["apps/x\\y"] ["apps/x/y", "apps/xy"] ["apps/x/y"]
  , BunCase ["a\\b/c"] ["a/b/c"] ["a/b/c"]
  , BunCase ["packages\\\\*"] ["packages/a"] []
  , BunCase ["apps/\\[id\\]/*"] ["apps/[id]/a", "apps/i/b"] ["apps/[id]/a"]
  , BunCase ["pkgs\\[ab\\]*"] ["pkgs[ab]x", "pkgs/x"] ["pkgs[ab]x"]
  , BunCase ["apps/x\\y*"] ["apps/xya", "apps/x/ya"] ["apps/xya"]
  , BunCase ["apps/\\{a,b\\}*"] ["apps/{a,b}x", "apps/ax"] ["apps/{a,b}x"]
  , BunCase ["packages\\a?"] ["packages/ab", "packages/a"] ["packages/ab"]
  , BunCase ["apps/\\*x*"] ["apps/*x1", "apps/ax1"] ["apps/*x1"]
  , BunCase ["apps/\\*"] ["apps/*", "apps/other"] ["apps/*"]
  , BunCase ["packages\\..\\a"] ["a", "packages/a"] ["a"]
  , BunCase ["tools\\..\\pkgs\\*"] ["pkgs/a", "tools/pkgs/a"] ["pkgs/a"]
  , BunCase ["packages\\*", "!packages\\b"] ["packages/a", "packages/b"] ["packages/a"]
  , BunCase ["packages\\*"] ["packages/.tmpl", "packages/a"] ["packages/a"]
  , BunCase ["build\\*"] ["build/CMakeFiles", "build/a"] ["build/a"]
  ]

spec :: Spec
spec = describe "bunListsWorkspace" $
  for_ bunCases $ \BunCase{entries, directories, bunWorkspaces} ->
    it ("lists the workspaces Bun finds for " <> show entries) $
      filter (bunListsWorkspace Posix entries ["root"] . Text.splitOn "/") directories `shouldBe` bunWorkspaces
