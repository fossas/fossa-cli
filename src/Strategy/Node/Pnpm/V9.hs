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
import Data.Maybe (isNothing, mapMaybe)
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

-- | Fold each platform variant's own snapshot into its version's snapshot.
--
-- pnpm 12.18 writes a snapshot @<name>\@<version>/variants/<tag>(<peers>)@
-- for a variant whose dependencies differ from the version's own archive (the
-- variant that targets @any@). @with_selected_variant_snapshots@
-- (pnpm/crates/deps-restorer/src/current_lockfile/variant_snapshots.rs at
-- v12.18.0) removes every such snapshot and, when the host selects that
-- variant, puts its dependencies and optional dependencies in place of those
-- of @<name>\@<version>(<peers>)@. It applies one only when that snapshot
-- exists and the package's resolution is @type: variations@.
--
-- fossa-cli reports one graph for every host, so it adds each variant's
-- dependencies to the version's own instead: a package any host installs is
-- reported, as a child of the package that brings it in. A dependency only
-- some hosts install as production is reported as production.
--
-- pnpm also checks that the tag names one of the package's variants and that
-- the version is a registry version. pnpm writes no other variant snapshot,
-- and only a registry version has a @variations@ resolution, so the
-- resolution check alone keeps a @file:@ path that holds @/variants/@ an
-- ordinary snapshot.
withVariantSnapshots ::
  Map Text PackageData ->
  HashMap SnapshotDepName [(SnapshotDepName, SnapShotDepRev)] ->
  HashMap SnapshotDepName [(SnapshotDepName, SnapShotDepRev)]
withVariantSnapshots packages allSnapshots =
  HashMap.foldrWithKey (\base edges -> HashMap.adjust (<> edges) base) ordinary variantEdges
  where
    variantSnapshotOf key = do
      (pkgKey, base) <- parseMaybe variantKey key
      pkg <- Map.lookup pkgKey packages
      case resolution pkg of
        PlatformVariantsResolve -> Just base
        _ -> Nothing
    variantEdges =
      HashMap.fromListWith (<>) . mapMaybe (\(key, edges) -> (,edges) <$> variantSnapshotOf key) $
        HashMap.toList allSnapshots
    ordinary = HashMap.filterWithKey (\key _ -> isNothing (variantSnapshotOf key)) allSnapshots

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
