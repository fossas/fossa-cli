module Strategy.Ruby.GemfileLock (
  analyze',
  findSections,
  buildGraph,
  unparsedSourceSections,
  Spec (..),
  SpecDep (..),
  DirectDep (..),
  DependencyOverride (..),
  Section (..),
) where

import Control.Effect.Diagnostics (Diagnostics, context, warn)
import Data.Char qualified as C
import Data.Foldable (traverse_)
import Data.Functor (void)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.String.Conversion (toString, toText)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Void (Void)
import DepTypes
import Effect.Grapher
import Effect.ReadFS
import Graphing (Graphing)
import Path
import Text.Megaparsec hiding (label)
import Text.Megaparsec.Char
import Text.Megaparsec.Char.Lexer qualified as L

type Remote = Text
type Revision = Text
type Branch = Text

data Section
  = GitSection Remote (Maybe Revision) (Maybe Branch) [Spec]
  | -- | A lockfile locked without a source, as with @bundle lock --local@ and
    -- no @source@ in the Gemfile, writes GEM with no @remote:@ row.
    GemSection (Maybe Remote) [Spec]
  | PathSection Remote [Spec]
  | PluginSection Remote [Spec]
  | DependencySection [DirectDep]
  | OverridesSection [DependencyOverride]
  | UnknownSection Text
  deriving (Eq, Ord, Show)

data Spec = Spec
  { specVersion :: Text
  , specName :: Text
  , specDeps :: [SpecDep]
  }
  deriving (Eq, Ord, Show)

newtype SpecDep = SpecDep
  { depName :: Text
  }
  deriving (Eq, Ord, Show)

newtype DirectDep = DirectDep
  { directName :: Text
  }
  deriving (Eq, Ord, Show)

-- | A row of OVERRIDES like @"B", with: "C", in: "A"@: the dependency of A on
-- B is replaced by one on C, or dropped when 'overrideWith' is 'Nothing'.
data DependencyOverride = DependencyOverride
  { overrideTarget :: Text
  , overrideWith :: Maybe Text
  , overrideIn :: Text
  }
  deriving (Eq, Ord, Show)

analyze' :: (Has ReadFS sig m, Has Diagnostics sig m) => Path Abs File -> m (Graphing Dependency)
analyze' file = do
  sections <- readContentsParser @[Section] findSections file
  traverse_ (warn . unparsedWarning) (unparsedSourceSections sections)
  context "Building dependency graph" $ pure (buildGraph sections)
  where
    unparsedWarning :: Text -> Text
    unparsedWarning header =
      "Could not parse a " <> header <> " section of " <> toText file <> ". Its gems are not reported."

-- | The headers of source sections that fell through to 'UnknownSection'.
-- 'buildGraph' reports only gems that have a spec row, so every gem of such a
-- section is missing from the graph.
unparsedSourceSections :: [Section] -> [Text]
unparsedSourceSections = filter (`elem` sourceHeaders) . mapMaybe unknownHeader
  where
    unknownHeader :: Section -> Maybe Text
    unknownHeader (UnknownSection line) = Just (Text.strip line)
    unknownHeader _ = Nothing

    sourceHeaders :: [Text]
    sourceHeaders = ["GIT", "GEM", "PATH", "PLUGIN SOURCE"]

newtype GemfilePkg = GemfilePkg {pkgName :: Text}
  deriving (Eq, Ord, Show)

type GemfileGrapher = LabeledGrapher GemfilePkg GemfileLabel

data GemfileLabel
  = GemfileVersion Text
  | -- | repo url, revision
    GitRemote Text (Maybe Text)
  | -- | url
    OtherRemote Text
  deriving (Eq, Ord, Show)

toDependency :: GemfilePkg -> Set GemfileLabel -> Dependency
toDependency pkg = foldr applyLabel start
  where
    start :: Dependency
    start =
      Dependency
        { dependencyType = GemType
        , dependencyName = pkgName pkg
        , dependencyVersion = Nothing
        , dependencyLocations = []
        , dependencyEnvironments = mempty
        , dependencyTags = Map.empty
        }

    applyLabel :: GemfileLabel -> Dependency -> Dependency
    applyLabel (GemfileVersion ver) dep = dep{dependencyVersion = dependencyVersion dep <|> (Just . CEq) ver}
    applyLabel (GitRemote repo maybeRevision) dep =
      dep{dependencyType = GitType, dependencyName = repo, dependencyVersion = (Just . CEq) =<< maybeRevision, dependencyLocations = maybe repo (\revision -> repo <> "@" <> revision) maybeRevision : dependencyLocations dep}
    applyLabel (OtherRemote loc) dep =
      dep{dependencyLocations = loc : dependencyLocations dep}

buildGraph :: [Section] -> Graphing Dependency
buildGraph sections =
  run . withLabeling toDependency $
    traverse_ addSection sections
  where
    -- Bundler::LockfileParser#parse_spec (lib/bundler/lockfile_parser.rb,
    -- Bundler 4.1.0) creates a spec only for a 4-space row under a source's
    -- @specs:@. A 6-space row below it only becomes a dependency of that spec,
    -- and #parse_dependency only records a DEPENDENCIES row as a dependency.
    -- So a gem named in either place without a row of its own is not in the
    -- bundle: @bundler@ itself, or a gem for a platform that isn't locked,
    -- like @gem "wdm", platforms: [:windows]@ on Linux.
    lockedNames :: Set Text
    lockedNames = Set.fromList $ concatMap (map specName . sourceSpecs) sections

    -- The specs of GIT, GEM, PATH and PLUGIN SOURCE sections. Bundler's
    -- LockfileParser reads all four the same way.
    sourceSpecs :: Section -> [Spec]
    sourceSpecs (GitSection _ _ _ specs) = specs
    sourceSpecs (GemSection _ specs) = specs
    sourceSpecs (PathSection _ specs) = specs
    sourceSpecs (PluginSection _ specs) = specs
    sourceSpecs DependencySection{} = []
    sourceSpecs OverridesSection{} = []
    sourceSpecs UnknownSection{} = []

    -- The lockfile keeps each spec's dependencies as published, so Bundler
    -- 4.1.0's @override "B", with: nil, in: "A"@ leaves B under A's row, with
    -- no row of its own, and @with: "C"@ locks C with no row naming it.
    -- Bundler applies OVERRIDES with Bundler::Override.rewrite_dependencies
    -- (lib/bundler/override.rb): the first override whose @in:@ is A and whose
    -- target is B replaces A's dependency on B with C, or drops it.
    rewrites :: Map (Text, Text) (Maybe Text)
    rewrites = Map.fromListWith (\_ first -> first) $ concatMap sectionRewrites sections

    sectionRewrites :: Section -> [((Text, Text), Maybe Text)]
    sectionRewrites (OverridesSection overrides) = map (\o -> ((overrideIn o, overrideTarget o), overrideWith o)) overrides
    sectionRewrites _ = []

    rewrite :: Text -> Text -> Maybe Text
    rewrite from dep = Map.findWithDefault (Just dep) (from, dep) rewrites

    addSection :: Has GemfileGrapher sig m => Section -> m ()
    addSection (DependencySection deps) =
      traverse_ (direct . GemfilePkg) . filter (`Set.member` lockedNames) $ map directName deps
    addSection (GitSection remote revision branch specs) =
      traverse_ (addSpec (Just $ GitRemote remote (revision <|> branch))) specs
    addSection (PathSection remote specs) =
      traverse_ (addSpec (Just $ OtherRemote remote)) specs
    addSection (GemSection remote specs) =
      traverse_ (addSpec (OtherRemote <$> remote)) specs
    addSection (PluginSection remote specs) =
      traverse_ (addSpec (Just $ OtherRemote remote)) specs
    addSection OverridesSection{} = pure ()
    addSection UnknownSection{} = pure ()

    addSpec :: Has GemfileGrapher sig m => Maybe GemfileLabel -> Spec -> m ()
    addSpec remoteLabel spec = do
      let pkg = GemfilePkg (specName spec)
          deps = mapMaybe (rewrite (specName spec) . depName) (specDeps spec)
      traverse_ (edge pkg . GemfilePkg) $ filter (`Set.member` lockedNames) deps
      -- add a label for version
      label pkg (GemfileVersion (specVersion spec))
      -- add a label for remote
      traverse_ (label pkg) remoteLabel

type Parser = Parsec Void Text

findSections :: Parser [Section]
findSections = manyTill (try gitSectionParser <|> try gemSectionParser <|> try pathSectionParser <|> try pluginSectionParser <|> try dependenciesSectionParser <|> try overridesSectionParser <|> unknownSection) eof

unknownSection :: Parser Section
unknownSection = UnknownSection <$ scn <*> restOfLine

restOfLine :: Parser Text
restOfLine = takeWhileP (Just "ignored") (not . isEndLine)

-- ignore content until the end of the line
ignored :: Parser ()
ignored = void $ takeWhileP (Just "ignored") (not . isEndLine)

gitSectionParser :: Parser Section
gitSectionParser = mkSectionParser "GIT" $ \propertyMap -> do
  remote <- lookupRawText "remote" propertyMap
  specs <- lookupRawSpecs "specs" propertyMap
  let revision = eitherToMaybe $ lookupRawText "revision" propertyMap
      branch = eitherToMaybe $ lookupRawText "branch" propertyMap
  pure $ GitSection remote revision branch specs

pathSectionParser :: Parser Section
pathSectionParser = mkSectionParser "PATH" $ \propertyMap -> do
  remote <- lookupRawText "remote" propertyMap
  specs <- lookupRawSpecs "specs" propertyMap
  pure $ PathSection remote specs

-- | A source plugin writes its own options next to @remote:@, such as @type:@.
pluginSectionParser :: Parser Section
pluginSectionParser = mkSectionParser "PLUGIN SOURCE" $ \propertyMap -> do
  remote <- lookupRawText "remote" propertyMap
  specs <- lookupRawSpecs "specs" propertyMap
  pure $ PluginSection remote specs

gemSectionParser :: Parser Section
gemSectionParser = mkSectionParser "GEM" $ \propertyMap -> do
  let remote = eitherToMaybe $ lookupRawText "remote" propertyMap
  specs <- lookupRawSpecs "specs" propertyMap
  pure $ GemSection remote specs

mkSectionParser :: Text -> (Map Text RawField -> Either Text Section) -> Parser Section
mkSectionParser sectionName toSection = L.nonIndented scn $
  L.indentBlock scn $ do
    _ <- chunk sectionName
    pure $ L.IndentMany Nothing propertiesToSection (try propertyParser <|> specPropertyParser)
  where
    propertiesToSection :: [(Text, RawField)] -> Parser Section
    propertiesToSection properties =
      let propertyMap = Map.fromList properties
          result :: Either Text Section
          result = toSection propertyMap
       in case result of
            Right x -> pure x
            Left y -> fail $ toString $ "could not parse " <> sectionName <> " section: " <> y

eitherToMaybe :: Either a b -> Maybe b
eitherToMaybe (Right a) = Just a
eitherToMaybe (Left _) = Nothing

lookupRawText :: Text -> Map Text RawField -> Either Text Text
lookupRawText key m = case Map.lookup key m of
  Just (RawText val) -> Right val
  _ -> Left $ "a value for " <> key <> " was unable to be found in the map"

lookupRawSpecs :: Text -> Map Text RawField -> Either Text [Spec]
lookupRawSpecs key m = case Map.lookup key m of
  Just (RawSpecs val) -> Right val
  _ -> Left $ "a value for " <> key <> " was unable to be found in the map"

data RawField
  = RawText Text
  | RawSpecs [Spec]
  deriving (Eq, Ord, Show)

propertyParser :: Parser (Text, RawField)
propertyParser = do
  remote <- findFieldName
  _ <- chunk ":"
  value <- textValue
  pure (remote, value)
  where
    findFieldName :: Parser Text
    findFieldName = takeWhileP (Just "field name") (/= ':')

    textValue :: Parser RawField
    textValue = do
      _ <- chunk " "
      RawText <$> restOfLine

specPropertyParser :: Parser (Text, RawField)
specPropertyParser = L.indentBlock scn $ do
  remote <- findFieldName
  _ <- chunk ":"
  pure $ L.IndentMany Nothing (\a -> pure (remote, RawSpecs a)) specParser
  where
    findFieldName :: Parser Text
    findFieldName = takeWhileP (Just "field name") (/= ':')

isEndLine :: Char -> Bool
isEndLine '\n' = True
isEndLine '\r' = True
isEndLine _ = False

specParser :: Parser Spec
specParser = L.indentBlock scn p
  where
    p = do
      name <- findDep
      version <- findVersion
      pure (L.IndentMany Nothing (pure . Spec version name) specDepParser)

specDepParser :: Parser SpecDep
specDepParser = do
  name <- findDep
  _ <- ignored
  pure $ SpecDep name

scn :: Parser ()
scn = L.space space1 empty empty

sc :: Parser ()
sc = L.space (void $ some (char ' ')) empty empty

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc

findDep :: Parser Text
findDep = lexeme (takeWhile1P (Just "dep") (not . C.isSpace))

findVersion :: Parser Text
findVersion = do
  _ <- char '('
  result <- lexeme (takeWhileP (Just "version") (/= ')'))
  _ <- char ')'
  pure result

dependenciesSectionParser :: Parser Section
dependenciesSectionParser = L.nonIndented scn $
  L.indentBlock scn $ do
    _ <- chunk "DEPENDENCIES"
    pure $ L.IndentMany Nothing (pure . DependencySection) findDependency

-- Check for the Bundler convention that uses !'s to signify if a dep is from remote.
-- We already check to see if the dep is part of another remote, so we can remove it.
-- https://groups.google.com/g/ruby-bundler/c/QxlNGzK3rEY
-- One supporting repository example: https://github.com/percy/example-rails/tree/master
findDependency :: Parser DirectDep
findDependency = do
  dep <- findDep
  _ <- ignored
  pure $ DirectDep $ fromMaybe dep $ Text.stripSuffix "!" dep

-- | OVERRIDES, which Bundler::Override#to_lock writes one per line:
--
-- > OVERRIDES
-- >   "em-websocket", with: nil, in: "jekyll"
-- >   "grpc", with: "grpc-lite", in: "google-cloud-pubsub", version: ">= 1.0"
-- >   "rack", version: "< 3"
-- >   :all, ruby: :ignore_upper
--
-- Only rows with @in:@ change which gems depend on which. The others change
-- version requirements, which the locked versions already reflect, so they're
-- parsed and dropped.
overridesSectionParser :: Parser Section
overridesSectionParser = L.nonIndented scn $
  L.indentBlock scn $ do
    _ <- chunk "OVERRIDES"
    pure $ L.IndentMany Nothing (pure . OverridesSection . catMaybes) overrideParser

data LockValue
  = LockString Text
  | LockSymbol Text
  | LockNil
  deriving (Eq, Ord, Show)

overrideParser :: Parser (Maybe DependencyOverride)
overrideParser = do
  target <- (Nothing <$ chunk ":all") <|> (Just <$> quoted)
  fields <- some ((,) <$> (chunk ", " *> fieldName <* chunk ": ") <*> lockValue)
  pure $ case (target, lookup "with" fields, lookup "in" fields) of
    (Just name, Just (LockString with), Just (LockString from)) -> Just (DependencyOverride name (Just with) from)
    (Just name, Just LockNil, Just (LockString from)) -> Just (DependencyOverride name Nothing from)
    _ -> Nothing
  where
    fieldName :: Parser Text
    fieldName = takeWhile1P (Just "field name") (\c -> C.isAsciiLower c || c == '_')

    lockValue :: Parser LockValue
    lockValue =
      LockString <$> quoted
        <|> LockSymbol <$> (char ':' *> fieldName)
        <|> LockNil <$ chunk "nil"

    quoted :: Parser Text
    quoted = between (char '"') (char '"') (takeWhileP (Just "quoted text") (/= '"'))
