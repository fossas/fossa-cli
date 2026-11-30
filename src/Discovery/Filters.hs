{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE TemplateHaskell #-}

module Discovery.Filters (
  AllFilters (..),
  targetFilterParser,
  applyFilters,
  FilterCombination,
  FilterMatch (..),
  FilterResult (..),
  apply,
  filterIsVSIOnly,
  comboInclude,
  comboExclude,
  comboIncludeWithGlobs,
  comboExcludeWithGlobs,
  combinedPaths,
  combinedPathGlobs,
  combinedTargets,
  Include,
  Exclude,
  pathAllowed,
  globMatchesDir,
  properAncestors,
  toolAllowed,
  nodeToolFamily,
  consumerAllowed,
  withMultiToolFilter,
  withToolFilter,
  ignoredPaths,
  isDefaultNonProductionPath,
  MavenScopeFilters (..),
  FilterSet (..),
  setInclude,
  setExclude,
  mavenScopeFilterSet,
  PathFilter (..),
  partitionPathFilters,
) where

import Control.Effect.Reader (Has, Reader, ask)
import Control.Monad ((<=<))
import Data.Aeson (FromJSON, ToJSON (toEncoding), defaultOptions, genericToEncoding, pairs, parseJSON, withText, (.=))
import Data.Glob (Glob, unGlob)
import Data.Glob qualified as Glob
import Data.List (find, isPrefixOf, (\\))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Semigroup (sconcat)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Set.NonEmpty (nonEmpty, toSet)
import Data.String.Conversion (toString, toText)
import Data.Text (Text)
import Data.Void (Void)
import GHC.Generics (Generic)
import Path (Abs, Dir, Path, Rel, dirname, isProperPrefixOf, mkRelDir, parent, parseRelDir, stripProperPrefix, toFilePath)
import System.FilePath qualified as FilePath
import System.FilePattern qualified as FilePattern
import Text.Megaparsec (
  MonadParsec (eof, takeWhileP, try),
  Parsec,
  satisfy,
  some,
  (<|>),
 )
import Text.Megaparsec.Char (alphaNumChar, char)
import Types (BuildTarget (..), DiscoveredProjectType (..), FoundTargets (FoundTargets, ProjectWithoutTargets), TargetFilter (..))

-- | filterIsVSIOnly is a very naive check for whether the user provided a filter for the VSI target *only*, at the root of the project with no path specified.
-- This decision was made because predicating VSI only scans is a stopgap until we have more broad support for *preemptive* analysis filtering.
-- VSI supports very large scans that the rest of our analysis may not.
filterIsVSIOnly :: AllFilters -> Bool
filterIsVSIOnly AllFilters{..} = do
  let includes = combinedTargets includeFilters
  length includes == 1 && any matches includes
  where
    matches f = case f of
      TypeTarget name -> name == "vsi"
      _ -> False

data AllFilters = AllFilters
  { includeFilters :: FilterCombination Include
  , excludeFilters :: FilterCombination Exclude
  }
  deriving (Eq, Ord, Show, Generic)

instance ToJSON AllFilters where
  toEncoding = genericToEncoding defaultOptions

instance Semigroup AllFilters where
  (AllFilters a1 b1) <> (AllFilters a2 b2) = AllFilters (a1 <> a2) (b1 <> b2)

instance Monoid AllFilters where
  mempty = AllFilters mempty mempty

data FilterCombination a = FilterCombination
  { _combinedTargets :: [TargetFilter]
  , _combinedPaths :: [Path Rel Dir]
  , _combinedPathGlobs :: [Glob Rel]
  }
  deriving (Eq, Ord, Show, Generic)

-- | Hand-written so the new @_combinedPathGlobs@ field is omitted when it's
-- empty. Otherwise every serialized 'FilterCombination' would gain a
-- @"_combinedPathGlobs":[]@ key compared to pre-glob-support encodings — even
-- in runs that don't configure any globs — which would break consumers that
-- pin on the JSON shape (telemetry, debug bundles).
instance ToJSON (FilterCombination a) where
  toEncoding fc =
    pairs $
      "_combinedTargets" .= _combinedTargets fc
        <> "_combinedPaths" .= _combinedPaths fc
        <> if null (_combinedPathGlobs fc) then mempty else "_combinedPathGlobs" .= _combinedPathGlobs fc

-- | A user-supplied path filter entry from `.fossa.yml`. Strings containing
-- `*` are parsed as 'Glob' patterns; all other strings are parsed as relative
-- directory paths, preserving the existing "match this directory and its
-- children" semantics.
data PathFilter
  = PathFilterDir (Path Rel Dir)
  | PathFilterGlob (Glob Rel)
  deriving (Eq, Ord, Show, Generic)

instance FromJSON PathFilter where
  parseJSON = withText "PathFilter" $ \txt ->
    let s = toString txt
     in if '*' `elem` s
          then pure . PathFilterGlob . Glob.unsafeGlobRel $ normalizeSlashes s
          else case parseRelDir s of
            Left err -> fail (show err)
            Right p -> pure $ PathFilterDir p

-- | Normalize backslashes to forward slashes. 'System.FilePattern' only treats
-- @/@ as a segment separator, so any user-supplied pattern or path containing
-- backslashes must be normalized before glob matching.
normalizeSlashes :: String -> String
normalizeSlashes = map toForwardSlash
  where
    toForwardSlash '\\' = '/'
    toForwardSlash c = c

-- | Split a list of user-supplied path filter entries into concrete directory
-- paths and glob patterns.
partitionPathFilters :: [PathFilter] -> ([Path Rel Dir], [Glob Rel])
partitionPathFilters = foldr go ([], [])
  where
    go (PathFilterDir p) (ps, gs) = (p : ps, gs)
    go (PathFilterGlob g) (ps, gs) = (ps, g : gs)

data MavenScopeFilters = MavenScopeIncludeFilters (FilterSet Include) | MavenScopeExcludeFilters (FilterSet Exclude)
  deriving (Eq, Ord, Show, Generic)

instance ToJSON MavenScopeFilters where
  toEncoding = genericToEncoding defaultOptions

newtype FilterSet a = FilterSet
  {scopes :: Set Text}
  deriving (Eq, Ord, Show, Generic)

instance ToJSON (FilterSet a) where
  toEncoding = genericToEncoding defaultOptions

instance Semigroup (FilterSet a) where
  (FilterSet a1) <> (FilterSet a2) = FilterSet (a1 <> a2)

instance Monoid (FilterSet a) where
  mempty = FilterSet mempty

type role FilterSet nominal
type role FilterCombination nominal

data Include

data Exclude

instance Semigroup (FilterCombination a) where
  (FilterCombination a1 b1 c1) <> (FilterCombination a2 b2 c2) =
    FilterCombination (a1 <> a2) (b1 <> b2) (c1 <> c2)

instance Monoid (FilterCombination a) where
  mempty = FilterCombination mempty mempty mempty

mavenScopeFilterSet :: MavenScopeFilters -> Set Text
mavenScopeFilterSet (MavenScopeIncludeFilters filterSet) = scopes filterSet
mavenScopeFilterSet (MavenScopeExcludeFilters filterSet) = scopes filterSet

withMultiToolFilter :: Has (Reader AllFilters) sig m => [DiscoveredProjectType] -> m [a] -> m [a]
withMultiToolFilter tools act = do
  filters <- ask
  let allowedSet = allowedTools filters
  if any (`Set.member` allowedSet) tools
    then act
    else pure mempty

withToolFilter :: Has (Reader AllFilters) sig m => DiscoveredProjectType -> m [a] -> m [a]
withToolFilter tool = withMultiToolFilter [tool]

toolAllowed :: AllFilters -> DiscoveredProjectType -> Bool
toolAllowed filters tool = tool `Set.member` allowedTools filters

-- | Tool families that are gated together: a consumer for a member of a
-- family is enabled when ANY member of the family is allowed — the same
-- any-of semantics 'withMultiToolFilter' applies inside multi-tool
-- strategies.
toolFamilies :: [[DiscoveredProjectType]]
toolFamilies = [nodeToolFamily]

-- | The JS package-manager family covered by the package.json strategy
-- ("Strategy.Node"): one strategy discovers Yarn, npm, pnpm, and Bun
-- workspaces, so they gate together.  Single definition — the broadcast gate
-- (via 'toolFamilies') and the strategy's own 'withMultiToolFilter' calls
-- must not drift apart.
nodeToolFamily :: [DiscoveredProjectType]
nodeToolFamily =
  [YarnProjectType, NpmProjectType, PnpmProjectType, BunProjectType]

-- | Whether a consumer of @tool@ may start under @filters@: 'toolAllowed',
-- except that a member of a 'toolFamilies' entry is allowed when any family
-- member is.
consumerAllowed :: AllFilters -> DiscoveredProjectType -> Bool
consumerAllowed filters tool =
  case find (elem tool) toolFamilies of
    Just family_ -> any (toolAllowed filters) family_
    Nothing -> toolAllowed filters tool

allowedTools :: AllFilters -> Set DiscoveredProjectType
allowedTools AllFilters{..} = (fullSet `Set.intersection` includeSet) `Set.difference` excludeSet
  where
    fullSet = Set.fromList allTools
    includedTargets = combinedTargets includeFilters
    excludedTargets = combinedTargets excludeFilters
    excludeSet = Set.fromList $ mapMaybe ((`Map.lookup` toolNameMap) <=< extractPureTool) excludedTargets
    includeSet =
      Set.fromList $
        if null includedTargets
          then allTools -- No includes means "include everything"
          else mapMaybe ((`Map.lookup` toolNameMap) . extractTool) includedTargets

toolNameMap :: Map Text DiscoveredProjectType
toolNameMap = Map.fromList $ map (\x -> (toText x, x)) allTools

allTools :: [DiscoveredProjectType]
allTools = enumFromTo minBound maxBound

extractTool :: TargetFilter -> Text
extractTool = \case
  TypeTarget txt -> txt
  TypeDirTarget txt _ -> txt
  TypeDirTargetTarget txt _ _ -> txt

extractPureTool :: TargetFilter -> Maybe Text
extractPureTool = \case
  TypeTarget txt -> Just txt
  _ -> Nothing

-- | For path filtering, we follow a few key rules:
-- * If a path is excluded we reject that path and all of its children.
-- * If a path is included, we allow that path and all of its parents and children.
-- * If no paths are specifically included, we only reject explicitly excluded paths and their children.
-- * If a path is excluded and included, it is rejected.
-- * Glob patterns (e.g. @**\/vendor\/**@) may appear alongside concrete paths.
--   A path is excluded if any exclusion glob matches it. Because tree walkers
--   skip excluded directories before descending, a glob like @**\/vendor@
--   prunes the entire @vendor@ subtree even if the glob itself does not match
--   every descendant.
-- TODO: Is it possible to allow conflicted items?  If so, is it possible without creating multiple versions of this function?
pathAllowed :: AllFilters -> Path Rel Dir -> Bool
pathAllowed AllFilters{..} path = isIncluded && not isExcluded
  where
    includeIsEmpty = null includedPaths && null includedGlobs
    isExcluded = isExcludedMember || isChildOfExcludeMember || isExcludedByGlob
    -- We include parents because our directory scanner will never make it to the included path without the parents
    -- We include children because our analysis filtering allows children of included members
    isIncluded =
      includeIsEmpty
        || isParentOfIncludeMember
        || isIncludeMember
        || isChildOfIncludeMember
        || isIncludedByGlob
        || isParentOfIncludedGlob
        || isChildOfIncludedGlob
    isIncludeMember = path `elem` includedPaths
    isExcludedMember = path `elem` excludedPaths
    isChildOfIncludeMember = any (`isProperPrefixOf` path) includedPaths
    isChildOfExcludeMember = any (`isProperPrefixOf` path) excludedPaths
    isParentOfIncludeMember = any (path `isProperPrefixOf`) includedPaths
    isExcludedByGlob = any (`globMatchesDir` path) excludedGlobs
    isIncludedByGlob = any (`globMatchesDir` path) includedGlobs
    -- A glob like @apps/*@ literally matches @apps/X@; if the walker is at
    -- @apps/@, @isIncludedByGlob@ is False (the glob requires one segment past
    -- @apps@), and without this branch the walker would refuse to descend and
    -- silently drop every project under @apps/@. Allow @path@ when its
    -- segments are a prefix of the glob's literal directory prefix
    -- (everything before the first wildcard); a glob whose first segment is
    -- @**@ has an empty literal prefix, so any path is a candidate ancestor.
    isParentOfIncludedGlob = any (pathSegmentsPrefixOf (pathSegments path)) includedGlobs
    -- Once an ancestor of @path@ matched an include glob, the walker should
    -- descend into all of @path@'s descendants — same semantics as
    -- @isChildOfIncludeMember@ for concrete includes.
    isChildOfIncludedGlob = any (\g -> any (g `globMatchesDir`) (properAncestors path)) includedGlobs
    includedPaths = combinedPaths includeFilters
    excludedPaths = combinedPaths excludeFilters
    includedGlobs = combinedPathGlobs includeFilters
    excludedGlobs = combinedPathGlobs excludeFilters

-- | Whether @projPath@ sits under one of the 'defaultNonProductionDirs'
-- relative to @baseDir@.  Matched per path component, not as a substring, so
-- @contest/@ is not @test/@ and @.github/@ is not @.git/@.  Components are
-- compared via their separator-normalized 'toFilePath' forms — @Path@ equality
-- is separator-style-sensitive on Windows (@mkRelDir@ compiles to @\\@ while
-- paths parsed from forward-slashed sources keep @/@), and would silently
-- never match there.  Callers normally pass a @projPath@ under @baseDir@; if
-- it is not (the container layers use a synthetic root), every component of
-- @projPath@ is checked instead.
isDefaultNonProductionPath :: Path Abs Dir -> Path Abs Dir -> Bool
isDefaultNonProductionPath baseDir projPath =
  maybe (check projPath) check (stripProperPrefix baseDir projPath)
  where
    check :: Path b Dir -> Bool
    check d =
      Set.member (dirKey (dirname d)) defaultNonProductionDirs
        || (isProperPrefixOf (parent d) d && check (parent d))

-- | The separator-normalized 'toFilePath' form of a directory's own name —
-- the key 'isDefaultNonProductionPath' matches on.
dirKey :: Path b Dir -> FilePath
dirKey = map sep . toFilePath
  where
    sep c
      | FilePath.isPathSeparator c = '/'
      | otherwise = c

-- | Directories whose contents are never analyzed unless
-- @--without-default-filters@ is passed.  Matched per path component, not as
-- a substring, so @contest/@ is not @test/@ and @.github/@ is not @.git/@.
-- Entries are TH-validated and stored in their separator-normalized
-- 'toFilePath' form — see 'dirKey'.
defaultNonProductionDirs :: Set FilePath
defaultNonProductionDirs =
  Set.fromList
    [ dirKey $(mkRelDir "dist-newstyle/")
    , dirKey $(mkRelDir "doc/")
    , dirKey $(mkRelDir "docs/")
    , dirKey $(mkRelDir "Documentation/")
    , dirKey $(mkRelDir "documentation/")
    , dirKey $(mkRelDir "test/")
    , dirKey $(mkRelDir "tests/")
    , dirKey $(mkRelDir "example/")
    , dirKey $(mkRelDir "examples/")
    , dirKey $(mkRelDir "vendor/")
    , dirKey $(mkRelDir "node_modules/")
    , dirKey $(mkRelDir ".venv/") -- python pdm package manager's pkgyard (similar to node_modules/)
    , dirKey $(mkRelDir ".pixi/") -- pixi's installed environments (similar to .venv/)
    , dirKey $(mkRelDir ".srclib-cache/")
    , dirKey $(mkRelDir "spec/")
    , dirKey $(mkRelDir "Godeps/")
    , dirKey $(mkRelDir ".git/")
    , dirKey $(mkRelDir "bower_components/")
    , dirKey $(mkRelDir "third_party/")
    , dirKey $(mkRelDir "third-party/")
    , dirKey $(mkRelDir "Carthage/")
    , dirKey $(mkRelDir "Checkouts/")
    , dirKey $(mkRelDir ".build/") -- SwiftPM build directory; dependency clones under checkouts/ carry their own manifests
    ]

-- | The default non-production directories, for rendering in the help text.
-- Entries carry a trailing path separator.
ignoredPaths :: [FilePath]
ignoredPaths = Set.toAscList defaultNonProductionDirs

comboInclude :: [TargetFilter] -> [Path Rel Dir] -> FilterCombination Include
comboInclude ts ps = FilterCombination ts ps []

comboExclude :: [TargetFilter] -> [Path Rel Dir] -> FilterCombination Exclude
comboExclude ts ps = FilterCombination ts ps []

comboIncludeWithGlobs :: [TargetFilter] -> [Path Rel Dir] -> [Glob Rel] -> FilterCombination Include
comboIncludeWithGlobs = FilterCombination

comboExcludeWithGlobs :: [TargetFilter] -> [Path Rel Dir] -> [Glob Rel] -> FilterCombination Exclude
comboExcludeWithGlobs = FilterCombination

setInclude :: (Set Text) -> FilterSet Include
setInclude = FilterSet

setExclude :: (Set Text) -> FilterSet Exclude
setExclude = FilterSet

combinedTargets :: FilterCombination a -> [TargetFilter]
combinedTargets = _combinedTargets

combinedPaths :: FilterCombination a -> [Path Rel Dir]
combinedPaths = _combinedPaths

combinedPathGlobs :: FilterCombination a -> [Glob Rel]
combinedPathGlobs = _combinedPathGlobs

-- applyFilters determines if legacy filters are present and if they need to converted to `TargetFilters` for filtering.
applyFilters :: AllFilters -> Text -> Path Rel Dir -> FoundTargets -> Maybe FoundTargets
applyFilters (AllFilters onlyFilters excludeFilters) tool dir = filterFoundTargets (apply onlyFilters excludeFilters tool dir)

-- finalizeResult combines a FilterResult with the targets that exist in a project and returns the final filtering Result
-- If the return value is Nothing, that means that no targets remain for scanning.
-- The second to last cases ensure that the final included targets are intersectioned with the targets that actually exist for a project.
-- The final case ensures that all excluded targets are removed from a projects final list of targets.
filterFoundTargets :: FilterResult -> FoundTargets -> Maybe FoundTargets
filterFoundTargets ResultNone _ = Nothing
filterFoundTargets _ ProjectWithoutTargets = Just ProjectWithoutTargets
filterFoundTargets ResultAll targets = Just targets
filterFoundTargets (ResultInclude found) (FoundTargets targets) = FoundTargets <$> nonEmpty (Set.intersection (toSet targets) $ Set.fromList $ NE.toList found)
filterFoundTargets (ResultExclude found) (FoundTargets targets) = FoundTargets <$> nonEmpty (Set.difference (toSet targets) $ Set.fromList $ NE.toList found)

-- (buildTargetFilters-only `union` pathFilters-only)
--   `subtract` (buildTargetFilters-exclude `union` pathFilters-exclude)
apply :: FilterCombination Include -> FilterCombination Exclude -> Text -> Path Rel Dir -> FilterResult
apply include exclude buildtool dir =
  dSubtract
    (fromMaybe MatchAll (applyComb include buildtool dir))
    (fromMaybe MatchNone (applyComb exclude buildtool dir))

-- Nothing = "Unknown" -- i.e., there were no filters that matched the buildtool + directories.
applyComb :: FilterCombination a -> Text -> Path Rel Dir -> Maybe FilterMatch
applyComb comb buildtool dir =
  buildTargetFiltersResult <> pathFiltersResult <> globFiltersResult
  where
    buildTargetFiltersResult :: Maybe FilterMatch
    buildTargetFiltersResult = foldMap' (\t -> applyTarget t buildtool dir) (combinedTargets comb)

    pathFiltersResult :: Maybe FilterMatch
    pathFiltersResult = foldMap' (`applyPath` dir) (combinedPaths comb)

    globFiltersResult :: Maybe FilterMatch
    globFiltersResult = foldMap' (`applyGlob` dir) (combinedPathGlobs comb)

applyTarget :: TargetFilter -> Text -> Path Rel Dir -> FilterMatch
applyTarget (TypeTarget t) u _ = if t == u then MatchAll else MatchNone
applyTarget (TypeDirTarget t p) u q = if t == u && p == q then MatchAll else MatchNone
applyTarget (TypeDirTargetTarget t p target) u q = if t == u && p == q then MatchSome (target NE.:| []) else MatchNone

-- (parent path) (child path)
applyPath :: Path Rel Dir -> Path Rel Dir -> FilterMatch
applyPath t u = if isProperPrefixOf t u || t == u then MatchAll else MatchNone

-- | Apply a glob pattern to a relative directory. Returns 'MatchAll' if the
-- glob matches the directory, else 'MatchNone'.
applyGlob :: Glob Rel -> Path Rel Dir -> FilterMatch
applyGlob g dir = if g `globMatchesDir` dir then MatchAll else MatchNone

-- | Match a glob against a relative directory path. Normalizes the path so
-- glob matching is portable: strips the trailing slash that 'toString' appends
-- to a 'Path Rel Dir' (so @node_modules/*@ matches @node_modules/foo/@), and
-- converts backslashes to forward slashes so user-supplied forward-slash
-- patterns match the backslash-separated paths produced on Windows.
globMatchesDir :: Glob Rel -> Path Rel Dir -> Bool
globMatchesDir glob dir = unGlob glob FilePattern.?== normalize (toString dir)
  where
    normalize :: String -> String
    normalize = trimTrailingSlash . normalizeSlashes

    trimTrailingSlash :: String -> String
    trimTrailingSlash s = case unsnoc s of
      Just (initSegs, '/') -> initSegs
      _ -> s

    -- Matches @Data.List.unsnoc@ from base-4.19 (GHC 9.8), which we can't
    -- import directly because the project supports @base >= 4.15@.
    unsnoc :: [a] -> Maybe ([a], a)
    unsnoc = foldr go Nothing
      where
        go x Nothing = Just ([], x)
        go x (Just (xs, y)) = Just (x : xs, y)

-- | Path components, in walk order. @"a/b/c/" -> ["a","b","c"]@. The trailing
-- empty segment that 'splitOn' would produce on a directory's @toFilePath@
-- result is dropped.
pathSegments :: Path Rel Dir -> [String]
pathSegments p =
  filter (not . null) $ goSplit (normalizeSlashes (toFilePath p))
  where
    goSplit :: String -> [String]
    goSplit s = case break (== '/') s of
      (h, []) -> [h]
      (h, _ : t) -> h : goSplit t

-- | True if @segs@ is a (possibly empty) prefix of @glob@'s literal directory
-- prefix — i.e. the segments before the first segment containing a wildcard.
-- A glob whose very first segment is wildcarded (e.g. @**\/foo@) has an empty
-- literal prefix and matches any input @segs@, because the @**@ can stand for
-- arbitrary ancestor directories.
pathSegmentsPrefixOf :: [String] -> Glob Rel -> Bool
pathSegmentsPrefixOf segs g =
  let prefix = takeWhile (notElem '*') (filter (not . null) (splitSlash (normalizeSlashes (unGlob g))))
   in -- An empty literal prefix means the glob's first segment is wildcarded
      -- (e.g. @**/service/**@, @*/foo@). The wildcard can stand for any
      -- ancestor segments, so any path is a candidate parent — let the walker
      -- descend, the actual match check ('isIncludedByGlob') will fire when
      -- it reaches a real match. Otherwise require @segs@ to be a prefix of
      -- the literal directory part.
      null prefix || segs `isPrefixOf` prefix
  where
    splitSlash :: String -> [String]
    splitSlash s = case break (== '/') s of
      (h, []) -> [h]
      (h, _ : t) -> h : splitSlash t

-- | Strict ancestors of a relative directory, ordered shallow-first. Excludes
-- both the repository root (which would be an empty 'Path Rel Dir' that
-- 'parseRelDir' won't accept anyway) and the directory itself.
properAncestors :: Path Rel Dir -> [Path Rel Dir]
properAncestors p =
  let segs = pathSegments p
      -- Strict, non-empty prefixes: e.g. ["a","b","c"] -> [["a"], ["a","b"]].
      properPrefixes = map (`take` segs) [1 .. length segs - 1]
   in mapMaybe (parseRelDir . joinSegments) properPrefixes
  where
    joinSegments :: [String] -> String
    joinSegments [] = ""
    joinSegments [x] = x <> "/"
    joinSegments (x : rest) = x <> "/" <> joinSegments rest

-- MatchNone <> MatchAll = MatchAll is the reason for this order
-- (MatchSome <> MatchAll) and (MatchAll <> MatchSome) outputs the results in MatchSome.
-- The implications of this are that if a TypeTargetFilter matches all targets and
-- a TypeDirTargetTargetFilter matches a specific target we will prefer the specific target.
instance Semigroup FilterMatch where
  MatchNone <> t = t
  t <> MatchNone = t
  t <> MatchAll = t
  MatchAll <> t = t
  MatchSome ts <> MatchSome us = MatchSome (ts <> us)

-- | 'foldMap', but only requires a 'Semigroup' instance.
--
-- When the provided list is empty, this returns 'Nothing'
foldMap' :: Semigroup s => (a -> s) -> [a] -> Maybe s
foldMap' f xs = sconcat <$> NE.nonEmpty (map f xs)

data FilterMatch = MatchNone | MatchAll | MatchSome (NE.NonEmpty BuildTarget)
  deriving (Eq, Ord, Show)

data FilterResult = ResultNone | ResultAll | ResultInclude (NE.NonEmpty BuildTarget) | ResultExclude (NE.NonEmpty BuildTarget)
  deriving (Eq, Ord, Show)

-- dSubtract -> IncludeMatches -> ExcludeMatches -> FilterResult
-- dSubtract defines how different types of include and exclude matches are merged to create a FilterResult.
dSubtract :: FilterMatch -> FilterMatch -> FilterResult
dSubtract _ MatchAll = ResultNone
dSubtract MatchNone _ = ResultNone
dSubtract MatchAll MatchNone = ResultAll
dSubtract MatchAll (MatchSome xs) = ResultExclude xs
dSubtract (MatchSome xs) MatchNone = ResultInclude xs
dSubtract (MatchSome xs) (MatchSome ys) = maybe ResultNone ResultInclude (neDifference xs ys)

-- | Compute the difference of two non-empty lists
neDifference :: Eq a => NE.NonEmpty a -> NE.NonEmpty a -> Maybe (NE.NonEmpty a)
neDifference xs ys = NE.nonEmpty (NE.toList xs \\ NE.toList ys)

type Parser = Parsec Void Text

targetFilterParser :: Parser TargetFilter
targetFilterParser = (try targetFilter <|> try projectFilter <|> typeFilter) <* eof
  where
    targetFilter = TypeDirTargetTarget <$> buildtool <* char '@' <*> path <* char ':' <*> target
    projectFilter = TypeDirTarget <$> buildtool <* char '@' <*> path
    typeFilter = TypeTarget <$> buildtool

    buildtool :: Parser Text
    buildtool = toText <$> some alphaNumChar

    path :: Parser (Path Rel Dir)
    path = do
      filepath <- some (satisfy (/= ':'))
      case parseRelDir filepath of
        Left err -> fail (show err)
        Right a -> pure a

    target :: Parser BuildTarget
    -- Empty for the Gradle root project, which list-targets prints as @gradle\@./:@.
    target = BuildTarget <$> takeWhileP Nothing (const True)
