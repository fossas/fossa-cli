module Bun.WorkspacesSpec (
  spec,
) where

import Data.Foldable (for_)
import Data.Glob (unsafeGlobRel)
import Data.Glob qualified as Glob
import Data.String.Conversion (toString)
import Data.Text (Text)
import Path (Abs, Dir, Path, parseAbsDir, parseAbsFile)
import Strategy.Node.Bun.Workspaces (bunWorkspaceGlob)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

-- | A root package.json's @workspaces@ entry, the directories with a
-- package.json, and the workspaces that Bun 1.5.0's @bun install@ wrote to
-- bun.lock for that layout.
data BunCase = BunCase
  { entry :: Text
  , directories :: [Text]
  , bunWorkspaces :: [Text]
  }

bunCases :: [BunCase]
bunCases =
  [ BunCase "packages\\*" ["packages/a", "packages/b"] ["packages/a", "packages/b"]
  , BunCase ".\\packages\\*" ["packages/a", "packages/b"] ["packages/a", "packages/b"]
  , BunCase "\\packages\\*" ["packages/a", "packages/b"] ["packages/a", "packages/b"]
  , BunCase "./packages\\*" ["packages/a"] ["packages/a"]
  , BunCase "packages\\*\\" ["packages/a"] ["packages/a"]
  , BunCase "packages\\**" ["packages/a", "packages/b/c"] ["packages/a", "packages/b/c"]
  , BunCase "packages\\a*" ["packages/ab", "packagesab"] ["packages/ab"]
  , BunCase "packages\\(x)*" ["packages/(x)a"] ["packages/(x)a"]
  , BunCase "packages\\a" ["packages/a", "packages/b"] ["packages/a"]
  , BunCase "\\abs\\x" ["abs/x"] ["abs/x"]
  , BunCase "apps/x\\y" ["apps/x/y", "apps/xy"] ["apps/x/y"]
  , BunCase "a\\b/c" ["a/b/c"] ["a/b/c"]
  , BunCase "packages\\\\*" ["packages/a"] []
  , BunCase "apps/\\[id\\]/*" ["apps/[id]/a", "apps/i/b"] ["apps/[id]/a"]
  , BunCase "pkgs\\[ab\\]*" ["pkgs[ab]x", "pkgs/x"] ["pkgs[ab]x"]
  , BunCase "apps/x\\y*" ["apps/xya", "apps/x/ya"] ["apps/xya"]
  , BunCase "apps/\\{a,b\\}*" ["apps/{a,b}x", "apps/ax"] ["apps/{a,b}x"]
  ]

spec :: Spec
spec = describe "bunWorkspaceGlob" $
  for_ bunCases $ \BunCase{entry, directories, bunWorkspaces} ->
    it ("matches the workspaces Bun finds for " <> toString entry) $
      case parseAbsDir "/root/" of
        Nothing -> expectationFailure "could not parse the root directory"
        Just root -> filter (matchesMember root entry) directories `shouldBe` bunWorkspaces

-- | Whether the glob matches @dir/package.json@ as the Node strategy qualifies
-- a workspace glob.
matchesMember :: Path Abs Dir -> Text -> Text -> Bool
matchesMember root written dir =
  let glob = Glob.normalize . Glob.append "package.json" . Glob.prefixWith root . bunWorkspaceGlob $ unsafeGlobRel (toString written)
   in maybe False (`Glob.matches` glob) $ parseAbsFile ("/root/" <> toString dir <> "/package.json")
