{-# LANGUAGE TemplateHaskell #-}

module Pnpm.V13LongKeySpec (
  spec,
) where

import Data.ByteString qualified as BS
import Data.Set qualified as Set
import Data.String.Conversion (toString)
import Data.Text (Text)
import DepTypes (
  DepEnvironment (EnvProduction),
  DepType (NodeJSType),
  Dependency (..),
  VerConstraint (CEq),
 )
import Graphing (Graphing)
import Graphing qualified
import Path (Abs, File, Path, mkRelFile, (</>))
import Path.IO (getCurrentDir)
import Strategy.Node.Pnpm.PnpmLock (buildGraph, parsePnpmLockfile)
import Test.Hspec (Spec, describe, expectationFailure, it, runIO, shouldBe)

-- | The registry packages a graph reports as production.
prodPackages :: Graphing Dependency -> Set.Set (Text, Maybe VerConstraint)
prodPackages = Set.fromList . map (\dep -> (dependencyName dep, dependencyVersion dep)) . filter (\dep -> dependencyType dep == NodeJSType && EnvProduction `Set.member` dependencyEnvironments dep) . Graphing.vertexList

-- | What `pnpm list --recursive --depth Infinity --json --prod` (12.19.0)
-- lists for the project: is-number 7.0.0, and the file: directory lp, whose
-- path is over 1024 characters long, with is-odd 3.0.1 and is-number 6.0.0
-- below it.
expected :: Set.Set (Text, Maybe VerConstraint)
expected = Set.fromList [("is-number", Just (CEq "6.0.0")), ("is-number", Just (CEq "7.0.0")), ("is-odd", Just (CEq "3.0.1"))]

reportsWhatPnpmLists :: Path Abs File -> Spec
reportsWhatPnpmLists lockfile = it "reports the packages pnpm lists" $ do
  contents <- BS.readFile (toString lockfile)
  case parsePnpmLockfile contents of
    Left err -> expectationFailure (toString err)
    Right docs -> prodPackages (buildGraph Nothing docs) `shouldBe` expected

spec :: Spec
spec = describe "pnpm lockfile with a package key longer than 1024 characters" $ do
  currentDir <- runIO getCurrentDir
  -- Both written by `pnpm install --lockfile-only` (12.19.0) for one
  -- project: package.json depends on is-number 7.0.0 and on
  -- `file:./vendor/<six 200-character directories>/lp`, whose package.json
  -- depends on is-odd 3.0.1.
  --
  -- With `lockfile: {format: v13}` pnpm writes the key `lp@file:vendor/...`
  -- as a JSON key, and reads the document back with a JSON parser.
  describe "v13 (JSON) document" $
    reportsWhatPnpmLists (currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-13-long-key/pnpm-lock.yaml"))
  -- Without the setting pnpm writes the same key as an explicit YAML key
  -- (`? lp@file:vendor/...`), which fossa-cli reads.
  describe "v9 (YAML) document" $
    reportsWhatPnpmLists (currentDir </> $(mkRelFile "test/Pnpm/testdata/pnpm-9-long-key/pnpm-lock.yaml"))
