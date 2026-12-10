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

import Data.HashMap.Strict (HashMap)
import Data.HashMap.Strict qualified as HashMap
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.String.Conversion (toText)
import Data.Text (Text)
import Data.Void (Void)
import DepTypes (DepEnvironment)
import Strategy.Node.Pnpm.Types (
  BuildGraphConfig (..),
  LabelingMode (LabelingOn),
  PackageData (resolution),
  PnpmLockFileSnapshots (snapshots),
  PnpmLockfileBase (lockfilePackages),
  PnpmLockfileV9 (..),
  Resolution (PlatformVariantsResolve),
  SnapShotDepRev,
  SnapshotDepName,
 )
import Strategy.Node.Pnpm.V4_8 (parseAtKey)
import Text.Megaparsec (Parsec, eof, lookAhead, manyTill, parseMaybe, satisfy, takeRest, takeWhile1P, (<|>))
import Text.Megaparsec.Char (char, string)

--
-- Key parsers
--

-- | Parse a v9-style key: @name@version@ (slash optional).
--
-- >> getPkgNameVersionV9 "@angular/core@1.0.0(babel@1.0.0)" = Just ("@angular/core", "1.0.0(babel@1.0.0)")
getPkgNameVersionV9 :: Text -> Maybe (Text, Text)
getPkgNameVersionV9 = parseAtKey False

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
    , bgcSnapshotEdges =
        HashMap.toList $
          withVariantSnapshots (lockfilePackages lockFile.lockfileBase) lockFile.lockfileSnapshots.snapshots
    , bgcCatalogs = lockFile.lockfileCatalogs
    }

--
-- Platform variants
--

-- | Add each platform variant's own snapshot to its version's snapshot.
--
-- pnpm 12.18 to 12.22 write a snapshot
-- @<name>\@<version>/variants/<tag>(<peers>)@ for a variant whose
-- dependencies differ from those of the version's own archive. An install
-- puts the dependencies of the variant its host selects in place of those of
-- @<name>\@<version>(<peers>)@ (@with_selected_variant_snapshots@,
-- pnpm/crates/deps-restorer/src/current_lockfile/variant_snapshots.rs at
-- v12.18.0). fossa-cli doesn't pick a host: the version's dependencies are
-- those of its own snapshot plus those of every variant snapshot. This may
-- report a dependency that only another kind of host installs, the safer
-- mistake for license scanning.
--
-- Only a package with a @variations@ resolution has variant snapshots, so a
-- @file:@ path that holds @/variants/@ stays an ordinary snapshot.
withVariantSnapshots ::
  Map Text PackageData ->
  HashMap SnapshotDepName [(SnapshotDepName, SnapShotDepRev)] ->
  HashMap SnapshotDepName [(SnapshotDepName, SnapShotDepRev)]
withVariantSnapshots packages allSnapshots =
  foldr (\(base, edges) -> HashMap.adjust (<> edges) base) (HashMap.difference allSnapshots variants) variants
  where
    variants = HashMap.mapMaybeWithKey (\key edges -> (,edges) <$> baseSnapshotOf key) allSnapshots
    baseSnapshotOf key = do
      (pkgKey, base) <- parseMaybe variantKey key
      pkg <- Map.lookup pkgKey packages
      case resolution pkg of
        PlatformVariantsResolve -> Just base
        _ -> Nothing

-- | A variant's snapshot key, @<name>\@<version>/variants/<tag>(<peers>)@,
-- as the package key @<name>\@<version>@ and the snapshot key of the
-- version's own snapshot, @<name>\@<version>(<peers>)@. As in pnpm's
-- @split_variant_key@, the key splits at its first @/variants/@, which must
-- come before any peer suffix, and the tag is non-empty and has no @/@.
variantKey :: Parsec Void Text (Text, Text)
variantKey = do
  pkgKey <- toText <$> manyTill (satisfy (/= '(')) (string "/variants/")
  _tag <- takeWhile1P (Just "variant tag") (\c -> c /= '(' && c /= '/')
  peers <- (lookAhead (char '(') *> takeRest) <|> ("" <$ eof)
  pure (pkgKey, pkgKey <> peers)
