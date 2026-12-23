module Bun.WorkspacesSpec (
  spec,
) where

import Data.Foldable (foldl', for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Strategy.Node.Bun.Workspaces (bunListsWorkspace, readBunWorkspaces)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | A root package.json's @workspaces@ entries, the directories with a named
-- package.json, and the workspaces that Bun 1.5.0's @bun install@ wrote to
-- bun.lock for that layout on Linux. The root is a directory named "project",
-- and the directories are relative to it.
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
  , BunCase ["packages\\+(a|b)"] ["packages/a", "packages/b", "packages/c"] ["packages/a", "packages/b"]
  , BunCase ["pkgs\\x+(a|b)y"] ["pkgs/xaby", "pkgs/xy", "pkgs/xcy"] ["pkgs/xaby"]
  , BunCase ["pkgs\\*(a)"] ["pkgs/a", "pkgs/aa", "pkgs/b"] ["pkgs/a", "pkgs/aa"]
  , BunCase ["pkgs\\@(a|b*)"] ["pkgs/a", "pkgs/bz", "pkgs/c"] ["pkgs/a", "pkgs/bz"]
  , BunCase ["pkgs\\x!(a|b)"] ["pkgs/xa", "pkgs/xb", "pkgs/xc", "pkgs/x"] ["pkgs/xc", "pkgs/x"]
  , BunCase ["pkgs\\+([a-c])"] ["pkgs/abc", "pkgs/abd"] ["pkgs/abc"]
  , BunCase ["pkgs\\a[bc]"] ["pkgs/ab", "pkgs/ac", "pkgs/ad"] ["pkgs/ab", "pkgs/ac"]
  , BunCase ["pkgs\\x{a,b}"] ["pkgs/xa", "pkgs/xb", "pkgs/xc"] ["pkgs/xa", "pkgs/xb"]
  , BunCase ["pkgs\\a{b,c{d,e}}"] ["pkgs/ab", "pkgs/acd", "pkgs/ace", "pkgs/ac"] ["pkgs/ab", "pkgs/acd", "pkgs/ace"]
  , BunCase ["pkgs\\x{a,b}\\*"] ["pkgs/xa/1", "pkgs/xb/1", "pkgs/xc/1"] ["pkgs/xa/1", "pkgs/xb/1"]
  , BunCase ["pkgs\\*.{js,ts}"] ["pkgs/a.js", "pkgs/b.ts", "pkgs/c.md"] ["pkgs/a.js", "pkgs/b.ts"]
  , BunCase ["pkgs\\{a,b"] ["pkgs/{a,b", "pkgs/a"] ["pkgs/{a,b"]
  , BunCase ["pkgs\\x{1..3}"] ["pkgs/x1", "pkgs/x2", "pkgs/x4", "pkgs/x02"] ["pkgs/x1", "pkgs/x2"]
  , BunCase ["pkgs\\x{01..03}"] ["pkgs/x01", "pkgs/x1", "pkgs/x03"] ["pkgs/x01", "pkgs/x03"]
  , BunCase ["pkgs\\x{1..9..2}"] ["pkgs/x1", "pkgs/x2", "pkgs/x9"] ["pkgs/x1", "pkgs/x9"]
  , BunCase ["pkgs\\x{-1..1}"] ["pkgs/x-1", "pkgs/x0", "pkgs/x1", "pkgs/x2"] ["pkgs/x-1", "pkgs/x0", "pkgs/x1"]
  , BunCase ["pkgs\\x{a..c..2}"] ["pkgs/xa", "pkgs/xb", "pkgs/xc"] ["pkgs/xa", "pkgs/xc"]
  , BunCase ["pkgs\\.*"] ["pkgs/.hidden", "pkgs/a"] ["pkgs/.hidden"]
  , BunCase [".config\\*"] [".config/a", "config/b"] [".config/a"]
  , BunCase ["pkgs\\**\\.d"] ["pkgs/a/.d", "pkgs/.d", "pkgs/.h/.d"] ["pkgs/a/.d", "pkgs/.d"]
  , BunCase ["build\\**"] ["build/a", "build/CMakeFiles/x", "build/.git/y", "build/node_modules/z"] ["build/a"]
  , BunCase ["node_modules\\*"] ["node_modules/a"] []
  , BunCase ["pkgs\\*\\..\\b"] ["pkgs/a", "pkgs/b"] ["pkgs/b"]
  , BunCase ["..\\shared"] ["../shared", "packages/a"] ["../shared"]
  , BunCase ["..\\**"] ["../sib", "../sib/x", "packages/a"] ["../sib", "../sib/x", "packages/a"]
  , BunCase ["..\\project\\packages\\*", "!packages\\b"] ["packages/a", "packages/b"] ["packages/a", "packages/b"]
  , BunCase ["..\\project\\packages\\*", "!../project/packages/b"] ["packages/a", "packages/b"] ["packages/a"]
  , BunCase ["pkgs\\*", "!pkgs/b"] ["pkgs/a", "pkgs/b"] ["pkgs/a"]
  , BunCase ["pkgs\\*", "!pkgs/**"] ["pkgs/a", "pkgs/b"] []
  , BunCase ["pkgs\\**", "!pkgs\\a"] ["pkgs/a", "pkgs/a/b", "pkgs/c"] ["pkgs/a/b", "pkgs/c"]
  , BunCase ["pkgs\\*", "!pkgs\\a*"] ["pkgs/a", "pkgs/ab", "pkgs/b"] ["pkgs/b"]
  , BunCase ["pkgs\\*", "!pkgs\\.b"] ["pkgs/a", "pkgs/.b", "pkgs/x"] ["pkgs/a", "pkgs/x"]
  , BunCase ["pkgs\\*", "!pkgs/[!a]"] ["pkgs/a", "pkgs/b", "pkgs/c"] ["pkgs/a"]
  , BunCase ["pkgs\\*", "!pkgs/{a,b}"] ["pkgs/a", "pkgs/b", "pkgs/c"] ["pkgs/c"]
  , BunCase ["pkgs\\a*", "!pkgs\\ab", "pkgs\\ab"] ["pkgs/a", "pkgs/ab", "pkgs/ac"] ["pkgs/a", "pkgs/ab", "pkgs/ac"]
  , BunCase ["!!pkgs\\*"] ["pkgs/a"] ["pkgs/a"]
  ]

spec :: Spec
spec = describe "bunListsWorkspace" $
  for_ bunCases $ \BunCase{entries, directories, bunWorkspaces} ->
    it ("lists the workspaces Bun finds for " <> show entries) $
      filter (bunListsWorkspace (readBunWorkspaces root entries) . resolve) directories `shouldBe` bunWorkspaces

root :: [Text]
root = ["tmp", "project"]

resolve :: Text -> [Text]
resolve = reverse . foldl' step (reverse root) . Text.splitOn "/"
  where
    step :: [Text] -> Text -> [Text]
    step dir segment = if segment == ".." then drop 1 dir else segment : dir
