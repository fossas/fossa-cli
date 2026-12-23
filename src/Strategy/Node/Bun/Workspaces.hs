-- | How Bun reads the @workspaces@ entries of a root package.json.
--
-- Follows @WorkspaceMap::process_names_array@ in Bun 1.5.0
-- (@src/install/lockfile/Package/WorkspaceMap.rs@), as
-- @WorkspaceMap::lists@ in the same file restates it without the disk. It
-- reads each entry with @workspaces_entry@
-- (@src/install/PackageManager/workspace_selection.rs@). An entry that
-- 'detectGlobSyntax' calls a glob is matched, unless it starts with @!@ and
-- so goes to @NegatedWorkspaces@. Any other entry is a path after
-- @from_portable@ (@src/paths/portable.rs@).
--
-- npm, Yarn and pnpm read their entries differently, so only Bun projects use
-- this.
module Strategy.Node.Bun.Workspaces (
  PathStyle (..),
  hostPathStyle,
  bunListsWorkspace,
) where

import Control.Monad (guard)
import Data.Foldable (foldl')
import Data.List (tails)
import Data.Maybe (fromMaybe)
import Data.String.Conversion (toString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Void (Void)
import System.Info qualified as SysInfo
import Text.Megaparsec (
  Parsec,
  anySingle,
  choice,
  eof,
  many,
  notFollowedBy,
  optional,
  parseMaybe,
  satisfy,
  some,
  takeWhileP,
  (<|>),
 )
import Text.Megaparsec.Char (char, string)

type Parser = Parsec Void Text

-- | Bun on Windows reads every @\\@ as a separator. On macOS and Linux a
-- @\\@ in a glob escapes the next character.
data PathStyle = Posix | Windows
  deriving (Eq, Show)

hostPathStyle :: PathStyle
hostPathStyle = if SysInfo.os == "mingw32" then Windows else Posix

-- | Whether Bun makes a directory a workspace of a root package.json, given
-- the root's @workspaces@ entries as written, the root directory's components
-- below the filesystem root, and the directory's components below the root.
-- The directory's package.json must have a @"name"@ too, which the caller
-- checks: @process_workspace_name@ skips a package without one.
--
-- An entry listed by its path is always a workspace. A glob's match is one
-- unless a @!@ entry excludes it.
bunListsWorkspace :: PathStyle -> [Text] -> [Text] -> [Text] -> Bool
bunListsWorkspace style entries root dir =
  not (null dir) && (any listsPath readings || (any globLists readings && not (any excludes readings)))
  where
    readings = map (readEntry style root) entries

    listsPath :: Entry -> Bool
    listsPath entry = case entry of
      PathEntry (Just (Resolved climbs segments)) -> segments == below climbs
      _ -> False

    -- @glob_lists@: a glob doesn't walk into @node_modules@, @.git@ or
    -- @CMakeFiles@, and its wildcards don't match a name that starts with @.@.
    globLists :: Entry -> Bool
    globLists entry = case entry of
      GlobEntry (Just (Resolved climbs segments)) ->
        let path = below climbs
         in not (any (`elem` ["node_modules", ".git", "CMakeFiles"]) path)
              && maybe False (\glob -> matchSegments HideDots glob (path <> ["package.json"])) (traverse parseSegment segments)
      _ -> False

    -- @NegatedWorkspaces::excludes@ matches the directory as written below
    -- the root, and @dir/**@ excludes @dir@ too, as it does here.
    excludes :: Entry -> Bool
    excludes entry = case entry of
      NegatedEntry globs -> any (maybe False (\glob -> matchSegments MatchDots glob dir)) globs
      _ -> False

    -- The root's last @climbs@ components, then the directory.
    below :: Int -> [Text]
    below climbs = drop (length root - climbs) root <> dir

-- | An entry after @workspaces_entry@. A 'Nothing' never matches: fossa
-- doesn't read a Windows absolute path or glob syntax other than @*@, @**@
-- and @?@, so such an entry doesn't make a workspace.
data Entry
  = PathEntry (Maybe Resolved)
  | GlobEntry (Maybe Resolved)
  | NegatedEntry [Maybe [Segment]]

-- | The segments of a path or glob without @.@, empty or inner @..@ segments.
-- They start that many of the root's last components above the root.
data Resolved = Resolved Int [Text]

readEntry :: PathStyle -> [Text] -> Text -> Entry
readEntry style root written =
  if detectGlobSyntax entry
    then case stripNegations written of
      (glob, True) -> NegatedEntry . map (traverse parseSegment . splitPath style) $ negatedGlobs glob
      _ -> GlobEntry . resolve $ splitPath style entry <> ["package.json"]
    else PathEntry . resolve . splitPath style $ fromPortable style entry
  where
    entry = workspacesEntry written

    -- @NegatedWorkspaces::take@: @!a\\.b@ can mean @a/.b@ or @a.b@, so it
    -- excludes both.
    negatedGlobs :: Text -> [Text]
    negatedGlobs glob =
      map trimNegated $
        if workspacesEntry glob == glob
          then [glob]
          else [workspacesEntry glob, glob]

    -- @NegatedWorkspaces::push@
    trimNegated :: Text -> Text
    trimNegated glob =
      let stripped = stripDotSlashes glob
          trimmed = Text.dropWhileEnd (`elem` ['/', '\\']) stripped
       in if Text.null trimmed then Text.take 1 stripped else trimmed

    stripDotSlashes :: Text -> Text
    stripDotSlashes glob = maybe glob stripDotSlashes (Text.stripPrefix "./" glob)

    -- @Path::resolve@ and @Path::join@ read @..@ without the disk.
    resolve :: [Text] -> Maybe Resolved
    resolve segments = case segments of
      "" : rest ->
        if style == Windows
          then Nothing
          else Just . Resolved (length root) . dropWhile (== "..") $ normalizeSegments rest
      first : _ ->
        if style == Windows && Text.isSuffixOf ":" first
          then Nothing
          else relative
      [] -> relative
      where
        relative =
          let (climbs, rest) = span (== "..") (normalizeSegments segments)
           in Just $ Resolved (length climbs) rest

stripNegations :: Text -> (Text, Bool)
stripNegations written =
  let (negations, glob) = Text.span (== '!') written
   in (glob, odd (Text.length negations))

splitPath :: PathStyle -> Text -> [Text]
splitPath style = Text.split (\c -> c == '/' || (style == Windows && c == '\\'))

-- | Drops empty and @.@ segments, and lets @..@ remove the segment before it.
-- A @..@ with nothing before it stays.
normalizeSegments :: [Text] -> [Text]
normalizeSegments = reverse . foldl' step []
  where
    step :: [Text] -> Text -> [Text]
    step done segment = case (segment, done) of
      ("", _) -> done
      (".", _) -> done
      ("..", []) -> [".."]
      ("..", ".." : _) -> ".." : done
      ("..", _ : rest) -> rest
      _ -> segment : done

-- | @workspaces_entry@: @packages\\*@ is @packages/*@. An entry is left as
-- written if, after its @!@s and one @./@, it has a @/@ or no @\\@, is @\\@ or
-- @.\\@, or has a @\\@ before a character that it would escape.
workspacesEntry :: Text -> Text
workspacesEntry written = fromMaybe written $ parseMaybe backslashSeparated written

backslashSeparated :: Parser Text
backslashSeparated = do
  negations <- takeWhileP Nothing (== '!')
  dotSlash <- fromMaybe "" <$> optional (string "./")
  first <- name
  rest <- some (char '\\' *> notFollowedBy (satisfy escapesNext) *> name)
  eof
  guard . not $ first `elem` ["", "."] && rest == [""]
  -- @from_portable@ reads a leading @\\@ as @./@, so it stays in the directory.
  let dot = if Text.null dotSlash && Text.null first then "." else ""
  pure $ negations <> dotSlash <> dot <> Text.intercalate "/" (first : rest)
  where
    name = takeWhileP Nothing (`notElem` ['/', '\\'])
    escapesNext = (`elem` ("[]{})!?,| \\" :: String))

-- | A character of a glob, after a @\\@ or not. A @\\@ at the end escapes
-- nothing.
data GlobChar
  = Plain Char
  | Escaped (Maybe Char)

-- | @detect_glob_syntax@: a leading @!@, or an unescaped @*@, @{@, @[@, @?@,
-- @\@(@, @+(@ or @!(@.
detectGlobSyntax :: Text -> Bool
detectGlobSyntax text = Text.isPrefixOf "!" text || maybe False go (parseMaybe (many globChar <* eof) text)
  where
    globChar :: Parser GlobChar
    globChar = (char '\\' *> (Escaped <$> optional anySingle)) <|> (Plain <$> anySingle)

    go :: [GlobChar] -> Bool
    go chars = case chars of
      Plain c : rest -> c `elem` ("*{[?" :: String) || (c `elem` ("@+!" :: String) && opensParen rest) || go rest
      Escaped _ : rest -> go rest
      [] -> False

    opensParen :: [GlobChar] -> Bool
    opensParen chars = case chars of
      Plain '(' : _ -> True
      _ -> False

-- | @from_portable@: on macOS and Linux a path that doesn't start with @/@
-- separates with @\\@ too, and a leading @\\@ is @./@.
fromPortable :: PathStyle -> Text -> Text
fromPortable style text =
  if style == Windows || Text.isPrefixOf "/" text
    then text
    else
      let slashed = Text.replace "\\" "/" text
       in if Text.isPrefixOf "/" slashed then "." <> slashed else slashed

data Segment
  = Globstar
  | Segment [GlobToken]

data GlobToken
  = Literal Char
  | AnyChar
  | AnyChars

-- | A segment of a glob, or 'Nothing' for syntax that fossa doesn't read:
-- brackets, braces and extglobs.
parseSegment :: Text -> Maybe Segment
parseSegment segment =
  if segment == "**"
    then Just Globstar
    else Segment <$> parseMaybe (many globToken <* eof) segment
  where
    globToken :: Parser GlobToken
    globToken =
      choice
        [ char '\\' *> (Literal . fromMaybe '\\' <$> optional anySingle)
        , AnyChars <$ some (char '*') <* notFollowedBy (char '(')
        , AnyChar <$ char '?' <* notFollowedBy (char '(')
        , Literal <$> satisfy (`elem` ("@+!" :: String)) <* notFollowedBy (char '(')
        , Literal <$> satisfy (`notElem` ("[{*?\\@+!" :: String))
        ]

-- | With 'HideDots', as in Bun's @Dots::Hide@, no wildcard matches a name
-- that starts with @.@.
data Dots = HideDots | MatchDots

matchSegments :: Dots -> [Segment] -> [Text] -> Bool
matchSegments dots glob names = case (glob, names) of
  ([], []) -> True
  (Globstar : rest, _) ->
    matchSegments dots rest names || case names of
      name : more -> wildcardMatches name && matchSegments dots glob more
      [] -> False
  (Segment tokens : rest, name : more) -> matchSegment tokens name && matchSegments dots rest more
  _ -> False
  where
    wildcardMatches :: Text -> Bool
    wildcardMatches name = case dots of
      HideDots -> not (Text.isPrefixOf "." name)
      MatchDots -> True

    matchSegment :: [GlobToken] -> Text -> Bool
    matchSegment tokens name =
      (case tokens of Literal _ : _ -> True; _ -> wildcardMatches name)
        && matchChars tokens (toString name)

    matchChars :: [GlobToken] -> String -> Bool
    matchChars tokens chars = case (tokens, chars) of
      ([], []) -> True
      (Literal c : rest, x : xs) -> c == x && matchChars rest xs
      (AnyChar : rest, _ : xs) -> matchChars rest xs
      (AnyChars : rest, _) -> any (matchChars rest) (tails chars)
      _ -> False
