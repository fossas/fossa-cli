{-# LANGUAGE OverloadedRecordDot #-}

module Strategy.Node.Pnpm.V9 (
  -- * Key parsers
  getPkgNameVersionV9,

  -- * Key builders
  mkPkgKeyV9,

  -- * Environment resolver
  toEnvEmpty,

  -- * Config
  buildGraphConfigV9,
) where

import Control.Applicative (optional)
import Data.HashMap.Strict qualified as HashMap
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Void (Void)
import DepTypes (DepEnvironment)
import Strategy.Node.Pnpm.Types (
  BuildGraphConfig (..),
  LabelingMode (LabelingOn),
  PnpmLockFileSnapshots (snapshots),
  PnpmLockfileV9 (..),
 )
import Text.Megaparsec (Parsec, anySingle, parseMaybe, takeWhile1P, takeWhileP)
import Text.Megaparsec.Char (char)

--
-- Key parsers
--

-- | Parse a v9-style key: @name@version@ (slash optional). It splits at the
-- first @\@@ after the first character, as pnpm's @PkgNameSuffix::from_str@
-- does, because a @file:@ version can contain an @\@@: @x\@file:libs/\@acme/x@.
--
-- >> getPkgNameVersionV9 "@angular/core@1.0.0(babel@1.0.0)" = Just ("@angular/core", "1.0.0(babel@1.0.0)")
getPkgNameVersionV9 :: Text -> Maybe (Text, Text)
getPkgNameVersionV9 = parseMaybe key
  where
    key :: Parsec Void Text (Text, Text)
    key = do
      _ <- optional (char '/')
      name <- Text.cons <$> anySingle <*> takeWhileP Nothing (/= '@')
      (name,) <$> (char '@' *> takeWhile1P Nothing (const True))

--
-- Key builders
--

-- | Build a registry package key for v9 format: @name@version@ (no leading slash)
mkPkgKeyV9 :: Text -> Text -> Text
mkPkgKeyV9 name version = name <> "@" <> version

--
-- Environment resolver
--

-- | For v9: start with empty environments; labels set them later.
toEnvEmpty :: Bool -> Set.Set DepEnvironment
toEnvEmpty _ = mempty

--
-- Config
--

-- | Config for lockfile version 9.
--
-- Snapshot edges come from the lockfile itself, so this is a function.
buildGraphConfigV9 :: PnpmLockfileV9 -> BuildGraphConfig
buildGraphConfigV9 lockFile =
  BuildGraphConfig
    { bgcGetPkgNameVersion = getPkgNameVersionV9
    , bgcMkPkgKey = mkPkgKeyV9
    , bgcToEnv = toEnvEmpty
    , bgcLabelingMode = LabelingOn
    , bgcSnapshotEdges = HashMap.toList lockFile.lockfileSnapshots.snapshots
    , bgcCatalogs = lockFile.lockfileCatalogs
    }
