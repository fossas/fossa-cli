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

import Data.Bifunctor (bimap)
import Data.Containers.ListUtils (nubOrd)
import Data.Either (partitionEithers)
import Data.HashMap.Strict (HashMap)
import Data.HashMap.Strict qualified as HashMap
import Data.List (sort, sortOn)
import Data.List.NonEmpty (NonEmpty ((:|)), nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (catMaybes, isJust, mapMaybe)
import Data.Ord (Down (Down))
import Data.Set qualified as Set
import Data.String.Conversion (toText)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Void (Void)
import DepTypes (DepEnvironment)
import Strategy.Node.Pnpm.Types (
  BuildGraphConfig (..),
  Floor (Floor),
  LabelingMode (LabelingOn),
  PackageData (resolution),
  Platform (..),
  PlatformVariant (..),
  PnpmLockFileSnapshots (snapshots),
  PnpmLockfileBase (lockfilePackages),
  PnpmLockfileV9 (..),
  Resolution (PlatformVariantsResolve),
  SnapShotDepRev,
  SnapshotDepName,
  effectiveLibc,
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
        bimap HashMap.toList (fmap HashMap.toList) $
          hostSnapshots (lockfilePackages lockFile.lockfileBase) lockFile.lockfileSnapshots.snapshots
    , bgcCatalogs = lockFile.lockfileCatalogs
    }

--
-- Platform variants
--

-- | The snapshots each host installs, once for each different set.
--
-- pnpm 12.18 to 12.22 write a snapshot @<name>\@<version>/variants/<tag>(<peers>)@
-- for a variant whose dependencies differ from those of the version's own
-- archive. @with_selected_variant_snapshots@
-- (pnpm/crates/deps-restorer/src/current_lockfile/variant_snapshots.rs at
-- v12.18.0) removes every such snapshot and, when the host selects that
-- variant ('selectedTag'), puts its dependencies and optional dependencies in
-- place of those of @<name>\@<version>(<peers>)@, if that snapshot exists.
-- fossa-cli does this for every host in 'hosts', so that no dependency path
-- goes through two hosts' variants. A lockfile without variant snapshots has
-- one set, its own ('Left').
--
-- pnpm also checks that the version is a registry version. pnpm writes no
-- other variant snapshot, and only a registry version has a @variations@
-- resolution, so the resolution check alone keeps a @file:@ path that holds
-- @/variants/@ an ordinary snapshot.
hostSnapshots ::
  Map Text PackageData ->
  HashMap SnapshotDepName [(SnapshotDepName, SnapShotDepRev)] ->
  Either
    (HashMap SnapshotDepName [(SnapshotDepName, SnapShotDepRev)])
    (NonEmpty (HashMap SnapshotDepName [(SnapshotDepName, SnapShotDepRev)]))
hostSnapshots packages allSnapshots =
  if null variantSnapshots
    then Left allSnapshots
    else Right (install <$> NonEmpty.nub (selectedOn <$> hosts platforms))
  where
    (variantSnapshots, ordinary) = partitionEithers $ map classify (HashMap.toList allSnapshots)
    classify (key, edges) = maybe (Right (key, edges)) Left (variantSnapshot key edges)
    variantSnapshot key edges = do
      (pkgKey, base, tag) <- parseMaybe variantKey key
      pkg <- Map.lookup pkgKey packages
      case resolution pkg of
        PlatformVariantsResolve variants -> Just (VariantSnapshot base tag variants edges)
        _ -> Nothing
    platforms = concatMap (concatMap variantPlatforms . snapshotVariants) variantSnapshots
    selectedOn host = filter (\snapshot -> selectedTag host (snapshotVariants snapshot) == Just (snapshotTag snapshot)) variantSnapshots
    install = foldr (\snapshot -> HashMap.adjust (const $ snapshotEdges snapshot) (snapshotBase snapshot)) (HashMap.fromList ordinary)

data VariantSnapshot = VariantSnapshot
  { snapshotBase :: SnapshotDepName
  -- ^ The version's own snapshot key, @<name>\@<version>(<peers>)@
  , snapshotTag :: Text
  , snapshotVariants :: [PlatformVariant]
  , snapshotEdges :: [(SnapshotDepName, SnapShotDepRev)]
  }
  deriving (Eq)

-- | A variant's snapshot key, @<name>\@<version>/variants/<tag>(<peers>)@,
-- as the package key @<name>\@<version>@, the version's own snapshot key
-- @<name>\@<version>(<peers>)@ and the tag. As in pnpm's @split_variant_key@,
-- the key splits at its first @/variants/@, which must come before any peer
-- suffix, and the tag is non-empty and has no @/@.
variantKey :: Parsec Void Text (Text, Text, Text)
variantKey = do
  pkgKey <- toText <$> manyTill (satisfy (/= '(')) (string "/variants/")
  tag <- takeWhile1P (Just "variant tag") (\c -> c /= '(' && c /= '/')
  peers <- (lookAhead (char '(') *> takeRest) <|> ("" <$ eof)
  pure (pkgKey, pkgKey <> peers, tag)

-- | One host for each way hosts differ in what 'selectedTag' gives for
-- @platforms@: a host none of them matches (it installs the @any@ archive or
-- nothing), and for each OS, CPU and C library they name, a host with each
-- combination of their floors and ABIs, or none of each. A host meets a
-- floor when its version is at least as high, so these are all the
-- combinations that select differently.
--
-- pnpm 12.18 links a registry package's variant for the running host
-- (@host_platform_selector@), whose floors come from @host_floors::detect@
-- (pnpm/crates/platform-variants/src/host_floors.rs at v12.18.0). That reads
-- the ABI from @node@, so it is always a @node-\<abi\>@ one, and the OS
-- version only on macOS. A floor the host doesn't report is never met, so no
-- host selects a variant for an Electron ABI or with a Windows version floor.
hosts :: [Platform] -> NonEmpty Platform
hosts platforms = Platform Nothing Nothing Nothing Nothing Nothing Nothing Nothing False :| concatMap hostsOn (nubOrd $ map system native)
  where
    native = filter (not . platformWasm32) platforms
    hostsOn sys@(os, cpu, libc) =
      let values field = nubOrd (Nothing : map field (filter ((== sys) . system) native))
       in Platform os cpu libc
            <$> values platformLibcVersion
            <*> (if os == Just "darwin" then values platformOsVersion else [Nothing])
            <*> values platformNapi
            <*> filter (all ("node-" `Text.isPrefixOf`)) (values platformNodeAbi)
            <*> pure False

system :: Platform -> (Maybe Text, Maybe Text, Maybe Text)
system platform = (platformOs platform, platformCpu platform, effectiveLibc platform)

-- | The tag of the variant pnpm installs on @host@, or 'Nothing' when it
-- installs the variant that targets @any@, or none. This is pnpm's
-- @selected_tag@, through @VariationsResolution::select@
-- (pnpm/crates/lockfile/src/resolution/variants.rs) and
-- @pnpm_platform_variants::select@
-- (pnpm/crates/platform-variants/src/selection.rs): the variant whose best
-- matching platform ranks highest wins, and a tie is an error that gives no
-- tag.
selectedTag :: Platform -> [PlatformVariant] -> Maybe Text
selectedTag host variants = case sortOn (Down . fst) (mapMaybe ranked variants) of
  (best, variant) : rest ->
    if variantIsAny variant || any ((== best) . fst) rest then Nothing else variantTag variant
  [] -> Nothing
  where
    ranked variant = (,variant) . maximum <$> nonEmpty (map rank . filter (matches host) $ variantPlatforms variant)

-- | @Platform::matches@: every host runs @wasm32@; any other platform needs
-- the host's OS, CPU and C library, a host version at least each floor, and
-- the host's ABI.
matches :: Platform -> Platform -> Bool
matches host platform =
  platformWasm32 platform
    || ( isJust (platformOs platform)
           && isJust (platformCpu platform)
           && system platform == system host
           && meets platformLibcVersion
           && meets platformOsVersion
           && meets platformNapi
           && all ((== platformNodeAbi host) . Just) (platformNodeAbi platform)
       )
  where
    meets :: Ord a => (Platform -> Maybe a) -> Bool
    meets field = all (\lowest -> maybe False (>= lowest) (field host)) (field platform)

-- | @Platform::rank@: native above @wasm32@, then more explicit constraints,
-- then the higher glibc and OS floors, then an exact ABI above an N-API floor
-- above none, and the higher N-API floor.
rank :: Platform -> (Bool, Int, Maybe Floor, Maybe Floor, (Int, Int))
rank platform =
  ( not (platformWasm32 platform)
  , if platformWasm32 platform then 1 else 2 + length (filter id constraints)
  , platformLibcVersion platform
  , platformOsVersion platform
  , case (platformNodeAbi platform, platformNapi platform) of
      (Just _, _) -> (2, 0)
      (Nothing, Just napi) -> (1, napi)
      (Nothing, Nothing) -> (0, 0)
  )
  where
    constraints =
      [ isJust (effectiveLibc platform)
      , isJust (platformLibcVersion platform)
      , isJust (platformOsVersion platform)
      , isJust (platformNapi platform) || isJust (platformNodeAbi platform)
      ]

-- | @PlatformAssetResolution::variant_tag@: the tags of the variant's
-- platforms (@Platform::tag@), sorted and joined with @+@, such as
-- @linux-x64+linux-x64-musl@. 'Nothing' when a platform has no OS or CPU.
variantTag :: PlatformVariant -> Maybe Text
variantTag = fmap (Text.intercalate "+" . sort) . traverse platformTag . variantPlatforms

platformTag :: Platform -> Maybe Text
platformTag platform =
  if platformWasm32 platform
    then Just "wasm32"
    else do
      os <- platformOs platform
      cpu <- platformCpu platform
      pure . Text.intercalate "-" $
        [os, cpu]
          <> catMaybes
            [ if platformLibc platform == Just "musl" then Just "musl" else Nothing
            , floorPart "manylinux" <$> platformLibcVersion platform
            , floorPart (if os == "win32" then "windows" else "macos") <$> platformOsVersion platform
            , ("napi" <>) . toText . show <$> platformNapi platform
            , Text.replace "-" "" <$> platformNodeAbi platform
            ]
  where
    floorPart prefix (Floor major minor) = prefix <> "_" <> toText (show major) <> "_" <> toText (show minor)
