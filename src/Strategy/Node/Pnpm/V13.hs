-- | pnpm's next lockfile format, @lockfileVersion: '13.0'@ (pnpm/rfcs#72).
-- pnpm 12.19 writes it when @pnpm-workspace.yaml@ sets @lockfile: {format: v13}@,
-- as JSON with tab indents and trailing commas (which YAML flow style allows):
--
-- > {
-- >   "lockfileVersion": "13.0",
-- >   "settings": {"catalogs": {"default": {"is-even": "1.0.0"}}},
-- >   "projects": {
-- >     ".": {
-- >       "dependencies": {
-- >         "is-even": "catalog:",
-- >         "b": "workspace:*",
-- >         "kind-of": {"specifier": "^6.0.3", "version": "6.0.3"},
-- >       },
-- >     },
-- >     "packages/b": {"name": "b"},
-- >   },
-- >   "packages": {
-- >     "is-even@1.0.0": {"integrity": "sha512-...", "dependencies": {"is-odd": "0.1.2"}},
-- >     "use-sync-external-store@1.2.0": {
-- >       "integrity": "sha512-...",
-- >       "peerDependencies": {"react": "^16.8.0 || ^17.0.0 || ^18.0.0"},
-- >       "snapshots": [
-- >         {"peerDependencies": {"react": {"version": "17.0.2"}}},
-- >         {"peerDependencies": {"react": {"version": "18.2.0"}}},
-- >       ],
-- >     },
-- >   },
-- > }
--
-- A project's dependency is its specifier alone when the version follows from
-- it. There is no @snapshots@ section: a package carries its dependencies, and
-- lists one snapshot per set of peers it is installed with. No key or
-- reference carries a peer suffix; the referrer's peers pick the snapshot.
--
-- 'parseNextLockfile' follows pnpm's own reader at v12.19.0,
-- @Lockfile::from_next@ (pnpm/crates/lockfile/src/next_format.rs) and the
-- @restore_sections@ it calls (next_format/read.rs), and builds the same
-- peer-suffixed v9 shape they build, which the v9 graph builder then reads.
module Strategy.Node.Pnpm.V13 (
  declaresNextFormat,
  lockfileMajor,
  parseNextLockfile,

  -- * for testing
  Implied (..),
  impliedVersion,
  linkPath,
) where

import Control.Applicative (optional, (<|>))
import Control.Monad (foldM, mfilter)
import Data.Aeson.Extra (TextLike (..))
import Data.Aeson.Types (FromJSON (..), Object, Parser, Value (..), withObject, (.!=), (.:), (.:?))
import Data.Aeson.Types qualified as Aeson
import Data.Foldable (find)
import Data.HashMap.Strict qualified as HashMap
import Data.List (foldl', sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.String.Conversion (toString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Extra (showT)
import Data.Void (Void)
import Strategy.Node.Pnpm.Types (
  DirectoryResolution (..),
  PackageData (..),
  PnpmCatalogs (..),
  PnpmLockFileSnapshots (..),
  PnpmLockfileBase (..),
  PnpmLockfileV9 (..),
  ProjectMap (..),
  ProjectMapDepMetadata (..),
  RegistryResolution (..),
  Resolution (..),
  withoutPeerDepSuffix,
 )
import Strategy.Node.Pnpm.V9 (getPkgNameVersionV9)
import Text.Megaparsec (Parsec, anySingle, parseMaybe, takeRest, takeWhile1P, takeWhileP, try)
import Text.Megaparsec.Char (char, string)
import Text.Megaparsec.Char.Lexer (decimal)

type TextParser = Parsec Void Text

-- | The major of a @lockfileVersion@: @9@ for @9.0@, @13@ for @13.0@.
lockfileMajor :: Text -> Maybe Int
lockfileMajor = parseMaybe (decimal <* optional (char '.' *> takeRest) :: TextParser Int)

-- | Whether a lockfile document is in the next format. As pnpm's
-- @declares_next_format@ does, only the major of its @lockfileVersion@ says:
-- the format can be written as JSON or as YAML.
declaresNextFormat :: Value -> Bool
declaresNextFormat (Object o) = (lockfileMajor . unTextLike =<< Aeson.parseMaybe (.: "lockfileVersion") o) == Just 13
declaresNextFormat _ = False

--
-- The document
--

-- | A reference to a package's dependency or peer: a version, with the peer
-- bindings (@with@) that name one of its snapshots where the referrer's scope
-- does not.
data NextRef = NextRef {refVersion :: Text, refWith :: Maybe (Map Text Text)}

instance FromJSON NextRef where
  parseJSON (String version) = pure $ NextRef version Nothing
  parseJSON value = withObject "NextRef" (\o -> NextRef <$> o .: "version" <*> o .:? "with") value

-- | A project's dependency: its specifier alone, or a map of the specifier,
-- the version when it does not follow from the specifier, and @with@.
data NextDep = NextDep Text (Maybe Text) (Maybe (Map Text Text))

instance FromJSON NextDep where
  parseJSON (String specifier) = pure $ NextDep specifier Nothing Nothing
  parseJSON value = withObject "NextDep" (\o -> NextDep <$> o .: "specifier" <*> o .:? "version" <*> o .:? "with") value

-- | One entry of a package's @peerDependencies@: the declared range alone, or
-- a map of the range, the version the peer is bound to, and @below: true@ for a
-- peer the package does not declare but passes down to a dependency.
data PeerEntry = PeerEntry {peerRange :: Maybe Text, peerBinding :: Maybe NextRef, peerBelow :: Bool}

instance FromJSON PeerEntry where
  parseJSON (String range) = pure $ PeerEntry (Just range) Nothing False
  parseJSON value = flip (withObject "PeerEntry") value $ \o -> do
    binding <- o .:? "version"
    with <- o .:? "with"
    PeerEntry <$> o .:? "specifier" <*> pure (flip NextRef with <$> binding) <*> o .:? "below" .!= False

-- | One peer snapshot of a package.
data Snapshot = Snapshot
  { snapDeps :: Map Text NextRef
  -- ^ @dependencies@, then @optionalDependencies@.
  , snapPeers :: Map Text NextRef
  -- ^ The package's own peers that are bound.
  , snapBelow :: Map Text NextRef
  -- ^ The peers bound below it from outside it.
  }

snapshotOf :: Object -> Parser Snapshot
snapshotOf o = do
  deps <- o .:? "dependencies" .!= mempty
  optionalDeps <- o .:? "optionalDependencies" .!= mempty
  peers <- o .:? "peerDependencies" .!= mempty
  let bound below = Map.mapMaybe (\entry -> if peerBelow entry == below then peerBinding entry else Nothing) peers
  pure $ Snapshot (Map.union deps optionalDeps) (bound False) (bound True)

-- | A snapshot of the @snapshots@ list with what the entry says for every
-- snapshot added back, as pnpm's @NextSnapshotEntry::over@ does.
over :: Snapshot -> Snapshot -> Snapshot
over shared own =
  Snapshot
    (Map.union (snapDeps shared) (snapDeps own))
    (Map.union (snapPeers shared) (snapPeers own))
    (Map.union (snapBelow shared) (snapBelow own))

-- | A @packages@ entry as its metadata and its snapshots, as pnpm's
-- @NextPackage::split@ reads it. The resolution is left out where it follows
-- from the entry: a registry package records its @integrity@ alone, and a
-- directory package's directory is the path of its @name\@file:<path>@ key.
parsePackage :: Text -> Value -> Parser (PackageData, [Snapshot])
parsePackage key = withObject "NextPackage" $ \o -> do
  shared <- snapshotOf o
  listed <- o .:? "snapshots" .!= []
  snapshots <- traverse (withObject "NextSnapshot" snapshotOf) listed
  peers <- o .:? "peerDependencies" .!= mempty
  resolution <- o .:? "resolution"
  integrity <- o .:? "integrity"
  resolved <- case (resolution, integrity) of
    (Just given, _) -> pure given
    (Nothing, Just hash) -> pure . RegistryResolve $ RegistryResolution hash
    (Nothing, Nothing) ->
      maybe (fail . toString $ "The lockfile records no resolution for " <> key) (pure . DirectoryResolve . DirectoryResolution) $
        parseMaybe (string "file:" *> takeWhile1P Nothing (const True) :: TextParser Text) . snd =<< getPkgNameVersionV9 key
  pure
    ( PackageData False Nothing resolved mempty (Map.mapMaybe peerRange peers)
    , if null snapshots then [shared] else map (over shared) snapshots
    )

-- | A project's @dependencies@, @devDependencies@, @configDependencies@ and
-- @optionalDependencies@. @configDependencies@ appear only in the env document.
data Groups a = Groups (Map Text a) (Map Text a) (Map Text a) (Map Text a)

groupsWithKey :: Applicative f => (Text -> a -> f b) -> Groups a -> f (Groups b)
groupsWithKey f (Groups prod dev config opt) =
  Groups <$> Map.traverseWithKey f prod <*> Map.traverseWithKey f dev <*> Map.traverseWithKey f config <*> Map.traverseWithKey f opt

-- | Every dependency of a project, in the order pnpm looks a name up in.
allGroups :: Groups a -> Map Text a
allGroups (Groups prod dev config opt) = Map.unions [prod, dev, opt, config]

data NextImporter = NextImporter {importerName :: Maybe Text, importerGroups :: Groups NextDep}

instance FromJSON NextImporter where
  parseJSON = withObject "NextImporter" $ \o -> do
    let group key = o .:? key .!= mempty
    NextImporter <$> o .:? "name" <*> (Groups <$> group "dependencies" <*> group "devDependencies" <*> group "configDependencies" <*> group "optionalDependencies")

--
-- Implied versions
--

-- | What a specifier's version follows from.
data Implied = Implied
  { impliedCatalogs :: Map Text (Map Text (Text, Text))
  -- ^ Catalog name, then package name, to the entry's specifier and version.
  , impliedInjected :: Map Text Text
  -- ^ The path of each injected workspace package, by name.
  , impliedLinked :: Map Text Text
  -- ^ The importer id of each workspace project, by the @name@ it records.
  }

data Specifier = Workspace (Maybe Text) | Catalog Text | Plain Text

-- | A package name: what precedes the first @\@@ after the first character.
packageName :: TextParser Text
packageName = Text.cons <$> anySingle <*> takeWhileP Nothing (/= '@')

specifierParser :: TextParser Specifier
specifierParser =
  (string "workspace:" *> (Workspace <$> optional (try (packageName <* char '@')) <* takeRest))
    <|> (string "catalog:" *> (Catalog <$> takeRest))
    <|> (Plain <$> (optional (string "npm:") *> takeRest))

-- | The version a project's @specifier@ implies for the dependency @alias@,
-- as pnpm's @implied_version@ says: an exact version implies itself,
-- @npm:name\@1.2.3@ implies @name\@1.2.3@, a @link:@ or @file:@ path itself,
-- @catalog:@ the catalog entry's version (as @name\@version@ for an @npm:@
-- alias), and @workspace:@ the injected package's @file:<path>@ or the linked
-- project's @link:<path>@. A package that is both injected and linked
-- implies nothing.
impliedVersion :: Implied -> Text -> Text -> Text -> Maybe Text
impliedVersion implied importerId alias specifier = case parseMaybe specifierParser specifier of
  Just (Workspace name) -> do
    let package = fromMaybe alias name
    case (Map.lookup package (impliedInjected implied), Map.lookup package (impliedLinked implied)) of
      (Just path, Nothing) -> Just $ maybe "" (<> "@") (mfilter (/= alias) name) <> "file:" <> path
      (Nothing, Just target) -> Just $ "link:" <> linkPath importerId target
      _ -> Nothing
  Just (Catalog catalog) -> do
    (catalogSpecifier, version) <- Map.lookup alias =<< Map.lookup (if Text.null catalog then "default" else catalog) (impliedCatalogs implied)
    pure $ case parseMaybe (string "npm:" *> (packageName <* optional (char '@' *> takeRest))) catalogSpecifier of
      Just name -> name <> "@" <> version
      Nothing -> version
  Just (Plain version) -> Just version
  Nothing -> Nothing

-- | The version a catalog entry's specifier implies: the specifier itself, or
-- the bare version of an @npm:name\@1.2.3@ alias (pnpm's
-- @catalog_implied_version@).
catalogImpliedVersion :: Text -> Maybe Text
catalogImpliedVersion specifier = case parseMaybe (string "npm:" *> takeRest :: TextParser Text) specifier of
  Just target -> parseMaybe (packageName *> char '@' *> takeRest) target
  Nothing -> Just specifier

-- | The @link:@ path from the importer @from@ to the importer @to@.
--
-- >> linkPath "packages/a" "packages/c" = "../c"
-- >> linkPath "." "packages/a" = "packages/a"
linkPath :: Text -> Text -> Text
linkPath from to = joined $ replicate (length fromPath - common) ".." <> drop common toPath
  where
    segments = filter (`notElem` ["", "."]) . Text.splitOn "/"
    fromPath = segments from
    toPath = segments to
    common = length . takeWhile id $ zipWith (==) fromPath toPath
    joined [] = "."
    joined path = Text.intercalate "/" path

-- | A name with several values has none.
unique :: [(Text, Text)] -> Map Text Text
unique = Map.mapMaybe id . Map.fromListWith (\_ _ -> Nothing) . map (fmap Just)

--
-- Peer snapshots
--

-- | A package's key and the position of one of its snapshots.
type Sid = (Text, Int)

data Referrer = FromImporter Text | FromSnapshot Sid

-- | What a version points at: a @link:@ path, or a @packages@ key.
data Target = LinkTarget Text | PackageTarget Text
  deriving (Eq)

-- | The target of the version of the dependency @alias@, without peer groups.
-- A version that names its package (an alias, @name\@1.0.0@) is a key of its
-- own, as pnpm's @looks_like_alias@ says: an @\@@ before any @(@ or @:@.
targetOf :: Text -> Text -> Target
targetOf alias version = fromMaybe (PackageTarget $ alias <> "@" <> withoutPeerDepSuffix version) $ parseMaybe target version
  where
    target :: TextParser Target
    target = (LinkTarget <$> (string "link:" *> takeRest)) <|> (PackageTarget <$> aliased)
    aliased = do
      scope <- optional (string "@")
      name <- takeWhile1P Nothing (`notElem` ['@', '(', ':'])
      bare <- char '@' *> takeWhileP Nothing (/= '(') <* takeRest
      pure $ fromMaybe "" scope <> name <> "@" <> bare

data Graph = Graph
  { graphSnapshots :: Map Sid Snapshot
  , graphCounts :: Map Text Int
  , graphScopes :: Map Text (Map Text (Text, Maybe (Map Text Text)))
  -- ^ Each importer's dependencies, with their versions written out.
  }

bindings :: Graph -> Sid -> [(Text, NextRef)]
bindings graph sid = maybe [] (\snapshot -> Map.toList (snapPeers snapshot) <> Map.toList (snapBelow snapshot)) $ Map.lookup sid (graphSnapshots graph)

-- | The snapshot of @target@ the referrer links, as pnpm's @Graph::choose@
-- picks it: the one snapshot, the first that binds every peer @with@ names,
-- or the one whose bindings agree best with the referrer's scope.
choose :: Graph -> Referrer -> Target -> Maybe (Map Text Text) -> Maybe Sid
choose _ _ (LinkTarget _) _ = Nothing
choose graph referrer (PackageTarget key) with = do
  count <- Map.lookup key (graphCounts graph)
  pure $ if count == 1 then (key, 0) else fromMaybe (inScope graph referrer key count) (withBindings graph key count =<< with)

-- | pnpm's @snapshot_with_bindings@.
withBindings :: Graph -> Text -> Int -> Map Text Text -> Maybe Sid
withBindings graph key count with = find bindsAll $ map (key,) [0 .. count - 1]
  where
    bindsAll sid = all (\(name, wanted) -> any (\(bound, ref) -> bound == name && wanted == withoutGroups (refVersion ref)) (bindings graph sid)) (Map.toList with)
    withoutGroups version = if "link:" `Text.isPrefixOf` version then version else withoutPeerDepSuffix version

-- | pnpm's @snapshot_in_scope@: the snapshot none of whose bindings disagrees
-- with the referrer's scope, agreeing on the most names, then binding the
-- fewest names the scope lacks; the first when every one disagrees.
inScope :: Graph -> Referrer -> Text -> Int -> Sid
inScope graph referrer key count =
  maybe (key, 0) fst . listToMaybe . sortOn rank $ mapMaybe (\index -> ((key, index),) <$> agreement (key, index)) [0 .. count - 1]
  where
    rank ((_, index), (agreeing, absent)) = (Down agreeing, absent, index)
    agreement sid = foldM tally (0 :: Int, 0 :: Int) (bindings graph sid)
    tally (agreeing, absent) (name, ref) = case bindingInScope graph referrer name ref of
      Just True -> Just (agreeing + 1, absent)
      Just False -> Nothing
      Nothing -> Just (agreeing, absent + 1)

-- | Whether the referrer's scope agrees with a binding, or 'Nothing' when it
-- lacks the name. A package is in the scope of its own dependencies.
bindingInScope :: Graph -> Referrer -> Text -> NextRef -> Maybe Bool
bindingInScope graph referrer name ref = case referrer of
  FromSnapshot sid@(key, _) -> case inSnapshotScope =<< Map.lookup sid (graphSnapshots graph) of
    Just scoped -> Just (targetOf name (refVersion scoped) == target)
    Nothing -> if (fst <$> getPkgNameVersionV9 key) == Just name && target == PackageTarget key then Just True else Nothing
  FromImporter importerId -> (\(version, _) -> targetOf name version == target) <$> (Map.lookup name =<< Map.lookup importerId (graphScopes graph))
  where
    target = targetOf name (refVersion ref)
    inSnapshotScope snapshot = Map.lookup name (snapDeps snapshot) <|> Map.lookup name (snapPeers snapshot) <|> Map.lookup name (snapBelow snapshot)

-- | pnpm orders package names by scope, then name: unscoped names first.
nameOrder :: Text -> (Maybe Text, Text)
nameOrder name = fromMaybe (Nothing, name) $ parseMaybe scoped name
  where
    scoped :: TextParser (Maybe Text, Text)
    scoped = (,) <$> (Just <$> (char '@' *> takeWhileP Nothing (/= '/') <* char '/')) <*> takeRest

data Walk = Walk {walkParent :: Map Sid Referrer, walkVisited :: Set Sid, walkStack :: [Sid]}

-- | The referrer that first reaches each snapshot, in pnpm's walk from the
-- importers in order (@Graph::parents@): the scope its peers are bound in.
parents :: Graph -> Map Sid (Map Text Sid) -> Map Text (Map Text Sid) -> Map Sid Referrer
parents graph children importerChildren = walkParent $ foldl' (\walk sid -> drain walk{walkStack = [sid]}) fromImporters unreached
  where
    sorted = map snd . sortOn (nameOrder . fst) . Map.toList
    fromImporters = foldl' (\walk (importerId, kids) -> drain $ foldl' (reach (FromImporter importerId)) walk (sorted kids)) (Walk mempty mempty []) (Map.toList importerChildren)
    unreached = filter (`Map.notMember` walkParent fromImporters) (Map.keys (graphSnapshots graph))
    reach referrer walk sid = walk{walkParent = Map.insertWith (\_ old -> old) sid referrer (walkParent walk), walkStack = sid : walkStack walk}
    drain walk = case walkStack walk of
      [] -> walk
      sid : rest ->
        if Set.member sid (walkVisited walk)
          then drain walk{walkStack = rest}
          else drain . foldl' (reachUnvisited sid) walk{walkStack = rest, walkVisited = Set.insert sid (walkVisited walk)} $ sorted (Map.findWithDefault mempty sid children)
    reachUnvisited sid walk child = if Set.member child (walkVisited walk) then walk else reach (FromSnapshot sid) walk child

--
-- The v9 shape
--

-- | The lockfile in the v9 shape: the importers with their versions written
-- out, and a peer-suffixed key for each snapshot, whose references point at
-- the snapshots pnpm's @restore_sections@ picks for them.
parseNextLockfile :: Value -> Parser PnpmLockfileV9
parseNextLockfile = withObject "pnpm next lockfile" $ \o -> do
  TextLike rawVersion <- o .: "lockfileVersion"
  settings <- o .:? "settings" .!= mempty
  catalogs <- Map.traverseWithKey (Map.traverseWithKey . catalogEntry) =<< settings .:? "catalogs" .!= mempty
  importers <- fromMaybe mempty <$> ((<|>) <$> o .:? "projects" <*> o .:? "importers")
  packages <- Map.traverseWithKey parsePackage =<< o .:? "packages" .!= mempty
  let implied =
        Implied
          { impliedCatalogs = catalogs
          , impliedInjected = unique $ mapMaybe injected (Map.keys packages)
          , impliedLinked = unique $ mapMaybe (\(importerId, importer) -> (,importerId) <$> importerName importer) (Map.toList importers)
          }
  resolved <- Map.traverseWithKey (\importerId -> groupsWithKey (resolveDep implied importerId) . importerGroups) importers
  let snapshots = Map.fromList . concatMap (\(key, (_, list)) -> zipWith (\index snapshot -> ((key, index), snapshot)) [0 ..] list) $ Map.toList packages
      graph = Graph snapshots (length . snd <$> packages) (allGroups <$> resolved)
      children = Map.mapWithKey (\sid -> Map.mapMaybeWithKey (\alias ref -> choose graph (FromSnapshot sid) (targetOf alias (refVersion ref)) (refWith ref)) . snapDeps) snapshots
      importerChildren = Map.mapWithKey (\importerId -> Map.mapMaybeWithKey (\alias (version, with) -> choose graph (FromImporter importerId) (targetOf alias version) with)) (graphScopes graph)
      parent = parents graph children importerChildren
      suffix (key, index) = if Map.findWithDefault 1 key (graphCounts graph) > 1 then "(" <> showT index <> ")" else ""
      restore version = maybe version ((withoutPeerDepSuffix version <>) . suffix)
      -- The snapshot that provides the peer @name@ a snapshot binds: pnpm's
      -- @Graph::provider@, which looks first at what the scope above links.
      provider sid name ref = case targetOf name (refVersion ref) of
        LinkTarget _ -> Nothing
        PackageTarget key -> do
          count <- Map.lookup key (graphCounts graph)
          pure $
            if count == 1
              then (key, 0)
              else fromMaybe (inScope graph (FromSnapshot sid) key count) $ (withBindings graph key count =<< refWith ref) <|> linkedAbove sid name key
      linkedAbove sid name key = go (Map.lookup sid parent) (Map.size snapshots)
        where
          go Nothing _ = Nothing
          go (Just current) steps =
            if steps < 0
              then Nothing
              else case mfilter ((== key) . fst) (linkedIn current) of
                Just found -> Just found
                Nothing -> go (above current) (steps - 1 :: Int)
          linkedIn (FromSnapshot sid') = (Map.lookup name =<< Map.lookup sid' children) <|> (if (fst <$> getPkgNameVersionV9 (fst sid')) == Just name then Just sid' else Nothing)
          linkedIn (FromImporter importerId) = Map.lookup name =<< Map.lookup importerId importerChildren
          above (FromSnapshot sid') = Map.lookup sid' parent
          above (FromImporter _) = Nothing
      -- A snapshot's own bound peers are its dependencies in the v9 shape;
      -- the peers bound below it are only names there.
      edges sid snapshot =
        Map.toList (Map.mapWithKey (\alias ref -> restore (refVersion ref) (Map.lookup alias =<< Map.lookup sid children)) (snapDeps snapshot))
          <> Map.toList (Map.mapWithKey (\name ref -> restore (refVersion ref) (provider sid name ref)) (snapPeers snapshot))
      projectMap importerId groups =
        let restoreDep alias (version, _) = ProjectMapDepMetadata $ restore version (Map.lookup alias =<< Map.lookup importerId importerChildren)
            Groups prod dev config opt = groups
         in ProjectMap (Map.mapWithKey restoreDep prod) (Map.mapWithKey restoreDep dev) (Map.mapWithKey restoreDep config) (Map.mapWithKey restoreDep opt)
  pure
    PnpmLockfileV9
      { lockfileBase = PnpmLockfileBase (Map.mapWithKey projectMap resolved) (fst <$> packages) rawVersion
      , lockfileSnapshots = PnpmLockFileSnapshots . HashMap.fromList . map (\(sid@(key, _), snapshot) -> (key <> suffix sid, edges sid snapshot)) $ Map.toList snapshots
      , lockfileCatalogs = PnpmCatalogs (fmap (fmap snd) catalogs)
      }
  where
    catalogEntry catalog name = \case
      String specifier -> maybe (fail . toString $ "The lockfile does not say which version " <> name <> " resolves to in the catalog " <> catalog) (pure . (specifier,)) (catalogImpliedVersion specifier)
      value -> withObject "catalog entry" (\entry -> (,) <$> entry .: "specifier" <*> entry .: "version") value
    injected key = do
      (name, version) <- getPkgNameVersionV9 key
      (name,) <$> parseMaybe (string "file:" *> takeWhile1P Nothing (const True) :: TextParser Text) version
    resolveDep implied importerId alias (NextDep specifier version with) =
      case version <|> impliedVersion implied importerId alias specifier of
        Just resolvedVersion -> pure (resolvedVersion, with)
        Nothing -> fail . toString $ "The lockfile does not say which version " <> alias <> " resolves to in " <> importerId <> ": nothing follows from the specifier " <> specifier
