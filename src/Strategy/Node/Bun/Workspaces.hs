-- | How Bun 1.5.0 reads the @workspaces@ entries of a root package.json that
-- have a backslash, which is what 1.5.0 changed.
--
-- Follows @WorkspaceMap::process_names_array@ in Bun 1.5.0
-- (@src/install/lockfile/Package/WorkspaceMap.rs@), as Bun on macOS and Linux
-- runs it. It reads each entry with @workspaces_entry@
-- (@src/install/PackageManager/workspace_selection.rs@). An entry that
-- 'detectGlobSyntax' calls a glob is walked with Bun's @GlobWalker@
-- (@src/glob/GlobWalker.rs@), unless it starts with @!@ and so goes to
-- @NegatedWorkspaces@. Any other entry is a path after @from_portable@
-- (@src/paths/portable.rs@).
module Strategy.Node.Bun.Workspaces (
  BunWorkspaces,
  readBunWorkspaces,
  bunListsWorkspace,
) where

import Control.Monad (guard)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, ord)
import Data.Foldable (foldl')
import Data.List (isPrefixOf, tails)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.String.Conversion (toString, toText)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Void (Void)
import Text.Megaparsec (
  Parsec,
  anySingle,
  choice,
  eof,
  many,
  match,
  notFollowedBy,
  oneOf,
  option,
  optional,
  parseMaybe,
  satisfy,
  some,
  takeWhileP,
  try,
  (<|>),
 )
import Text.Megaparsec.Char (char, string)
import Text.Megaparsec.Char.Lexer (decimal)

type Parser = Parsec Void Text

-- | A root's @workspaces@ entries as Bun 1.5.0 reads them: the directories
-- that its backslash entries list, by path or by glob, and the @!@ entries.
-- Directories are lists of components below the filesystem root.
data BunWorkspaces = BunWorkspaces
  { workspaceRoot :: [Text]
  , listedDirs :: [[Text]]
  , walkedGlobs :: [WalkedGlob]
  , negatedGlobs :: [Pattern]
  }

-- | Reads the entries of the root in the given directory. Only the entries
-- with a backslash list workspaces here, but every @!@ entry excludes the
-- directories that those globs match.
readBunWorkspaces :: [Text] -> [Text] -> BunWorkspaces
readBunWorkspaces root written =
  BunWorkspaces
    { workspaceRoot = root
    , listedDirs = mapMaybe listedDir listing
    , walkedGlobs = mapMaybe walkedGlob listing
    , negatedGlobs = concatMap negated kept
    }
  where
    kept = filter (`notElem` ["", ".", "./", ".\\"]) written
    listing = filter (Text.elem '\\') kept

    listedDir :: Text -> Maybe [Text]
    listedDir entry = do
      let converted = workspacesEntry entry
      guard . not $ detectGlobSyntax converted
      segments <- relativeSegments $ fromPortable converted
      let (climbs, rest) = span (== "..") (normalizeSegments segments)
      pure $ take (length root - length climbs) root <> rest

    walkedGlob :: Text -> Maybe WalkedGlob
    walkedGlob entry = do
      let converted = workspacesEntry entry
      guard $ detectGlobSyntax converted && not (snd (stripNegations entry))
      segments <- relativeSegments converted
      -- The pattern is @Path::join(&[user_pattern, b"package.json"])@. The walk
      -- goes up for each leading @..@, and then reads the directory at each
      -- component, even one without glob syntax.
      let (climbs, components) = span (== "..") . normalizeSegments $ segments <> ["package.json"]
      pure
        WalkedGlob
          { walkBase = take (length root - length climbs) root
          , walkClimbs = climbs
          , walkComponents = zipWith readComponent components (map (Text.intercalate "/") (tails components))
          }

    -- @NegatedWorkspaces::take@: @!a\\.b@ can mean @a/.b@ or @a.b@, so it
    -- excludes both. @NegatedWorkspaces::push@ trims them.
    negated :: Text -> [Pattern]
    negated entry = case stripNegations entry of
      (glob, True) ->
        -- @NegatedWorkspaces::excludes@: @dir/**@ excludes @dir@ too.
        let globs = map trimNegated $ if workspacesEntry glob == glob then [glob] else [workspacesEntry glob, glob]
         in mapMaybe readPattern $ globs <> mapMaybe (Text.stripSuffix "/**") globs
      _ -> []

    trimNegated :: Text -> Text
    trimNegated glob =
      let stripped = stripDotSlashes glob
          trimmed = Text.dropWhileEnd (`elem` ['/', '\\']) stripped
       in if Text.null trimmed then Text.take 1 stripped else trimmed

    stripDotSlashes :: Text -> Text
    stripDotSlashes glob = maybe glob stripDotSlashes (Text.stripPrefix "./" glob)

    -- fossa doesn't read an absolute entry.
    relativeSegments :: Text -> Maybe [Text]
    relativeSegments text = if Text.isPrefixOf "/" text then Nothing else Just (Text.splitOn "/" text)

-- | Whether Bun makes a directory a workspace of the root, given that the
-- directory's package.json has a @"name"@, as @process_workspace_name@
-- requires. A directory listed by its path is always a workspace. A glob's
-- match is one unless a @!@ entry matches the path that the walk reports.
bunListsWorkspace :: BunWorkspaces -> [Text] -> Bool
bunListsWorkspace BunWorkspaces{workspaceRoot, listedDirs, walkedGlobs, negatedGlobs} dir =
  dir /= workspaceRoot && (dir `elem` listedDirs || any (maybe False (not . excluded) . walkTo dir) walkedGlobs)
  where
    excluded :: Text -> Bool
    excluded path = any (`matchesPattern` path) negatedGlobs

-- | A glob as the walk reads it: it starts in the 'walkBase' directory, which
-- it reports as the @..@s of 'walkClimbs', and matches each component below
-- it in turn.
data WalkedGlob = WalkedGlob
  { walkBase :: [Text]
  , walkClimbs :: [Text]
  , walkComponents :: [Component]
  }

-- | The path that a glob's walk reports for the package.json in a directory,
-- without the file name.
walkTo :: [Text] -> WalkedGlob -> Maybe Text
walkTo dir WalkedGlob{walkBase, walkClimbs, walkComponents} = do
  below <- stripListPrefix walkBase dir
  guard $ walks walkComponents (below <> ["package.json"])
  pure . Text.intercalate "/" $ walkClimbs <> below
  where
    stripListPrefix :: [Text] -> [Text] -> Maybe [Text]
    stripListPrefix prefix path = if prefix `isPrefixOf` path then Just (drop (length prefix) path) else Nothing

-- | A component of a pattern, and its text.
data Component = Component Text ComponentMatch

-- | @SyntaxHint@: how the walk matches a name against a component.
data ComponentMatch
  = Exactly Text
  | AnyName
  | AnyDirectories
  | EndsWith Text
  | Matches Pattern
  | MatchesNothing

-- | @GlobWalker::make_component@, given the component and the pattern from
-- the component on. The walk compares a component without syntax, or the end
-- of a @*.js@ one, as written, escapes included.
readComponent :: Text -> Text -> Component
readComponent text fromHere =
  Component text $
    if not (hasSpecialSyntax text)
      then Exactly text
      else case text of
        "*" -> AnyName
        "**" -> AnyDirectories
        _ ->
          if Text.isPrefixOf "*." text && not (Text.any (`elem` ("[{?*(" :: String)) (Text.drop 2 fromHere))
            then EndsWith (Text.drop 1 text)
            else maybe MatchesNothing Matches (readPattern text)

-- | @GlobWalker::check_special_syntax@ reads an escaped token as syntax too.
hasSpecialSyntax :: Text -> Bool
hasSpecialSyntax text = Text.any (`elem` ("*[{?!" :: String)) text || hasExtglobPrefix text

hasExtglobPrefix :: Text -> Bool
hasExtglobPrefix text = maybe False hasExtglob (parseMaybe (many globChar <* eof) text)
  where
    hasExtglob :: [GlobChar] -> Bool
    hasExtglob chars = case chars of
      Plain c : rest@(Plain '(' : _) -> c `elem` ("@+!" :: String) || hasExtglob rest
      _ : rest -> hasExtglob rest
      [] -> False

-- | @GlobWalker::match_pattern_impl@ and @match_pattern_dir@: names in
-- @node_modules@, @.git@ and @CMakeFiles@ are skipped, a name that starts with
-- @.@ only matches a component that starts with @.@, and @**@ doesn't go
-- into such a directory.
walks :: [Component] -> [Text] -> Bool
walks components names = case (components, names) of
  ([], []) -> True
  (Component _ AnyDirectories : rest, _) ->
    walks rest names || case names of
      name : more -> not (ignored name || Text.isPrefixOf "." name) && walks components more
      [] -> False
  (component : rest, name : more) -> takes component name && walks rest more
  _ -> False
  where
    ignored :: Text -> Bool
    ignored = (`elem` ["node_modules", ".git", "CMakeFiles"])

    takes :: Component -> Text -> Bool
    takes (Component text how) name =
      not (ignored name)
        && (not (Text.isPrefixOf "." name) || Text.isPrefixOf "." text)
        && case how of
          Exactly literal -> literal == name
          AnyName -> True
          AnyDirectories -> True
          EndsWith suffix -> Text.isSuffixOf suffix name
          Matches glob -> matchesPattern glob name
          MatchesNothing -> False

stripNegations :: Text -> (Text, Bool)
stripNegations written =
  let (negations, glob) = Text.span (== '!') written
   in (glob, odd (Text.length negations))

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

globChar :: Parser GlobChar
globChar = (char '\\' *> (Escaped <$> optional anySingle)) <|> (Plain <$> anySingle)

-- | @detect_glob_syntax@: a leading @!@, or an unescaped @*@, @{@, @[@, @?@,
-- @\@(@, @+(@ or @!(@.
detectGlobSyntax :: Text -> Bool
detectGlobSyntax text = Text.isPrefixOf "!" text || hasExtglobPrefix text || maybe False go (parseMaybe (many globChar <* eof) text)
  where
    go :: [GlobChar] -> Bool
    go chars = case chars of
      Plain c : rest -> c `elem` ("*{[?" :: String) || go rest
      Escaped _ : rest -> go rest
      [] -> False

-- | @from_portable@: on macOS and Linux a path that doesn't start with @/@
-- separates with @\\@ too, and a leading @\\@ is @./@.
fromPortable :: Text -> Text
fromPortable text =
  if Text.isPrefixOf "/" text
    then text
    else
      let slashed = Text.replace "\\" "/" text
       in if Text.isPrefixOf "/" slashed then "." <> slashed else slashed

-- | A pattern of Bun's glob matcher (@src/glob/matcher.rs@), and whether an
-- odd number of leading @!@s negate it.
data Pattern = Pattern Bool [Piece]

data Piece
  = Literal Char
  | AnyChar
  | Star
  | -- | A @**/@ that starts a segment: any number of whole segments.
    Globstar
  | -- | A @**@ that ends the pattern and starts a segment: the rest of the path.
    GlobstarEnd
  | Class Bool [(Char, Char)]
  | Group Repeat [[Piece]]
  | Sequence BraceSequence

-- | @{a,b}@ and @\@(a|b)@ are 'One', @?(a)@ is 'Optional', and so on.
data Repeat
  = One
  | Optional
  | ZeroOrMore
  | OneOrMore
  | NoneOf

-- | A brace sequence like @{1..3}@, @{01..10}@, @{1..9..2}@ or @{a..e}@:
-- @Sequence@ in matcher.rs.
data BraceSequence = BraceSequence
  { sequenceFrom :: Integer
  , sequenceTo :: Integer
  , sequenceStep :: Integer
  , sequenceOf :: SequenceOf
  }

-- | Numbers have the width they are padded to, if a bound has a leading zero,
-- and the length of the longer bound.
data SequenceOf
  = Letters
  | Numbers Int Int

readPattern :: Text -> Maybe Pattern
readPattern = parseMaybe patternP

-- | An unclosed @[@, @{@ or @(@, and a @(@ without one of @?*+\@!@ before it,
-- are literal.
patternP :: Parser Pattern
patternP = do
  negations <- many (try (char '!' <* notFollowedBy (char '(')))
  Pattern (odd (length negations)) <$> piecesP [] True <* eof
  where
    -- The pieces up to one of the characters that end an alternative of the
    -- group they are in. 'True' if they start a segment.
    piecesP :: String -> Bool -> Parser [Piece]
    piecesP stops startsSegment = do
      next <- optional (notFollowedBy (oneOf stops) *> pieceP startsSegment)
      case next of
        Nothing -> pure []
        Just (piece, nextStartsSegment) -> (piece :) <$> piecesP stops nextStartsSegment

    pieceP :: Bool -> Parser (Piece, Bool)
    pieceP startsSegment =
      choice
        [ (,False) . Literal <$> (char '\\' *> option '\\' anySingle)
        , (,False) <$> try (extglobP startsSegment)
        , (,False) <$> try (braceP startsSegment)
        , (,False) <$> try classP
        , if startsSegment then try globstarP else fail "not at the start of a segment"
        , (AnyChar, False) <$ char '?'
        , (Star, False) <$ char '*'
        , (Literal '/', True) <$ char '/'
        , (,False) . Literal <$> anySingle
        ]

    globstarP :: Parser (Piece, Bool)
    globstarP = string "**" *> (((Globstar, True) <$ char '/') <|> ((GlobstarEnd, False) <$ eof))

    alternativesP :: Char -> Char -> Bool -> Parser [[Piece]]
    alternativesP separator close startsSegment = do
      first <- piecesP [separator, close] startsSegment
      rest <- many (char separator *> piecesP [separator, close] startsSegment)
      _ <- char close
      pure (first : rest)

    extglobP :: Bool -> Parser Piece
    extglobP startsSegment = do
      repeats <-
        choice
          [ Optional <$ char '?'
          , ZeroOrMore <$ char '*'
          , OneOrMore <$ char '+'
          , One <$ char '@'
          , NoneOf <$ char '!'
          ]
      _ <- char '('
      Group repeats <$> alternativesP '|' ')' startsSegment

    -- A group of one alternative and no group in it may be a sequence.
    braceP :: Bool -> Parser Piece
    braceP startsSegment = do
      _ <- char '{'
      (written, alternatives) <- match (alternativesP ',' '}' startsSegment)
      let braces = case alternatives of
            [alternative] -> if any isGroup alternative then Nothing else parseMaybe braceSequenceP (Text.dropEnd 1 written)
            _ -> Nothing
      pure $ maybe (Group One alternatives) Sequence braces

    isGroup :: Piece -> Bool
    isGroup piece = case piece of
      Group _ _ -> True
      _ -> False

    -- @class_end@: the first character can be @]@, and @a-]@ is no range.
    classP :: Parser Piece
    classP = do
      _ <- char '['
      negated <- option False (True <$ oneOf ['^', '!'])
      first <- rangeP
      rest <- many (notFollowedBy (char ']') *> rangeP)
      _ <- char ']'
      pure $ Class negated (first : rest)

    rangeP :: Parser (Char, Char)
    rangeP = do
      low <- classCharP
      high <- option low (try (char '-' *> notFollowedBy (char ']') *> classCharP))
      pure (low, high)

    classCharP :: Parser Char
    classCharP = (char '\\' *> anySingle) <|> anySingle

-- | @Sequence::read@
braceSequenceP :: Parser BraceSequence
braceSequenceP = try letters <|> numbers
  where
    letters = do
      from <- satisfy isAsciiLetter
      to <- string ".." *> satisfy isAsciiLetter
      step <- stepP
      eof
      pure $ BraceSequence (toInteger (ord from)) (toInteger (ord to)) step Letters

    numbers = do
      (fromWritten, from) <- match signedNumber
      (toWritten, to) <- string ".." *> match signedNumber
      step <- stepP
      eof
      let width = if isPadded fromWritten || isPadded toWritten then max (Text.length fromWritten) (Text.length toWritten) else 0
      pure . BraceSequence from to step $ Numbers width (max (Text.length fromWritten) (Text.length toWritten))

    stepP :: Parser Integer
    stepP = option 1 (string ".." *> (max 1 . abs <$> signedNumber))

    isPadded :: Text -> Bool
    isPadded text = case toString (fromMaybe text (Text.stripPrefix "-" text)) of
      '0' : next : _ -> isDigit next
      _ -> False

-- | A @-@ and digits.
signedNumber :: Parser Integer
signedNumber = option id (negate <$ char '-') <*> decimal

isAsciiLetter :: Char -> Bool
isAsciiLetter c = isAsciiLower c || isAsciiUpper c

-- | @Sequence::has@: whether the text is spelled like a value of the sequence.
sequenceHas :: BraceSequence -> String -> Bool
sequenceHas braces text = case sequenceOf braces of
  Letters -> case text of
    [c] -> c /= '\\' && sequenceHasValue braces (toInteger (ord c))
    _ -> False
  Numbers width _ -> fromMaybe False $ do
    value <- parseMaybe (signedNumber <* eof) (toText text)
    let digits = fromMaybe text (stripCharPrefix '-' text)
        zeros = min (length (takeWhile (== '0') digits)) (length digits - 1)
    guard . not $ isPrefixOf "0" digits && length digits > 1 && length text /= width
    pure $
      sequenceHasValue braces value
        && not (value == 0 && length digits < length text)
        && (if zeros == 0 then length text >= width else length text == width)
  where
    stripCharPrefix :: Char -> String -> Maybe String
    stripCharPrefix c chars = case chars of
      x : rest -> if x == c then Just rest else Nothing
      [] -> Nothing

sequenceHasValue :: BraceSequence -> Integer -> Bool
sequenceHasValue BraceSequence{sequenceFrom, sequenceTo, sequenceStep} value =
  min sequenceFrom sequenceTo <= value
    && value <= max sequenceFrom sequenceTo
    && abs (value - sequenceFrom) `mod` sequenceStep == 0

-- | The most characters that a value of the sequence has.
sequenceLongest :: BraceSequence -> Int
sequenceLongest braces = case sequenceOf braces of
  Letters -> 1
  Numbers _ longest -> longest

-- | @r#match@ with @Dots::Match@: @*@, @?@ and @!(a)@ don't match a @/@.
matchesPattern :: Pattern -> Text -> Bool
matchesPattern (Pattern negated pieces) text = matchPieces pieces (toString text) null /= negated

-- | Whether the pieces match the start of the text, and the continuation
-- matches what they leave.
matchPieces :: [Piece] -> String -> (String -> Bool) -> Bool
matchPieces pieces text continue = case pieces of
  [] -> continue text
  piece : rest -> matchPiece piece text (\after -> matchPieces rest after continue)

matchPiece :: Piece -> String -> (String -> Bool) -> Bool
matchPiece piece text continue = case piece of
  Literal c -> takesChar (== c)
  AnyChar -> takesChar (/= '/')
  Class negated ranges -> takesChar (\c -> any (\(low, high) -> low <= c && c <= high) ranges /= negated)
  Star -> any continue (inSegment text)
  Globstar -> continue text || any continue (afterSeparators text)
  GlobstarEnd -> any continue (tails text)
  Group One alternatives -> anyAlternative alternatives text continue
  Group Optional alternatives -> continue text || anyAlternative alternatives text continue
  Group ZeroOrMore alternatives -> continue text || repeatFrom alternatives text
  Group OneOrMore alternatives -> repeatFrom alternatives text
  -- The @(@ of @!(a)@ stands for a @*@, and the group matches if that does
  -- and no alternative does, each followed by the rest of the pattern.
  Group NoneOf alternatives -> any continue (inSegment text) && not (anyAlternative alternatives text continue)
  Sequence braces ->
    (sequenceHasNothing braces && continue text)
      || any (\n -> let (taken, rest) = splitAt n text in length taken == n && sequenceHas braces taken && continue rest) [1 .. sequenceLongest braces]
  where
    takesChar :: (Char -> Bool) -> Bool
    takesChar accepts = case text of
      c : rest -> accepts c && continue rest
      [] -> False

    anyAlternative :: [[Piece]] -> String -> (String -> Bool) -> Bool
    anyAlternative alternatives from after = any (\alternative -> matchPieces alternative from after) alternatives

    -- A group repeats only after it has taken a character.
    repeatFrom :: [[Piece]] -> String -> Bool
    repeatFrom alternatives from =
      anyAlternative alternatives from $ \after ->
        continue after || (length after < length from && repeatFrom alternatives after)

    inSegment :: String -> [String]
    inSegment chars =
      chars : case chars of
        c : rest -> if c == '/' then [] else inSegment rest
        [] -> []

    afterSeparators :: String -> [String]
    afterSeparators chars = case break (== '/') chars of
      (_, _ : rest) -> rest : afterSeparators rest
      _ -> []

-- | @Sequence::has_nothing@: bash expands the @\\@ in a range like @{A..z}@
-- to nothing.
sequenceHasNothing :: BraceSequence -> Bool
sequenceHasNothing braces = case sequenceOf braces of
  Letters -> sequenceHasValue braces (toInteger (ord '\\'))
  Numbers _ _ -> False
