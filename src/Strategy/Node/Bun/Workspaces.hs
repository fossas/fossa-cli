-- | Which directories a Bun root's @workspaces@ entries with a backslash
-- fold into the Bun project. Bun 1.5.0 changed how it reads a backslash.
--
-- Follows @WorkspaceMap::process_names_array@ in Bun 1.5.0
-- (@src/install/lockfile/Package/WorkspaceMap.rs@), as Bun on macOS and Linux
-- runs it. It reads each entry with @workspaces_entry@
-- (@src/install/PackageManager/workspace_selection.rs@). An entry that
-- 'detectGlobSyntax' calls a glob is walked with Bun's @GlobWalker@
-- (@src/glob/GlobWalker.rs@), and any other entry is a path after
-- @from_portable@ (@src/paths/portable.rs@).
--
-- Bun then leaves out some of the directories that a glob walks to: those that
-- a @!@ entry excludes, those whose package.json has no @"name"@, dot
-- directories, and @node_modules@, @.git@ and @CMakeFiles@. These are folded
-- here all the same, as they are for the same entry written with @/@. fossa
-- reads the Bun project's packages from bun.lock, so a folded directory adds no
-- packages, whereas a directory left out would be its own npm project.
module Strategy.Node.Bun.Workspaces (
  BunWorkspaces,
  readBunWorkspaces,
  bunWorkspaceMatches,
  workspacesEntry,
) where

import Control.Monad (guard)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, ord)
import Data.Foldable (foldl')
import Data.List (stripPrefix, tails)
import Data.Maybe (fromMaybe, isJust, mapMaybe)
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
  takeRest,
  takeWhileP,
  try,
  (<|>),
 )
import Text.Megaparsec.Char (char, string)
import Text.Megaparsec.Char.Lexer (decimal, signed)

type Parser = Parsec Void Text

-- | The directories that a root's backslash entries list by path, and the
-- globs that they walk. Directories are lists of components below the
-- filesystem root.
data BunWorkspaces = BunWorkspaces
  { workspaceRoot :: [Text]
  , listedDirs :: [[Text]]
  , walkedGlobs :: [WalkedGlob]
  }

-- | Reads the entries of the root in the given directory. Entries without a
-- backslash, and the @!@ entries that @NegatedWorkspaces::take@ keeps from the
-- walk, list nothing here, and a @!@ entry excludes nothing.
readBunWorkspaces :: [Text] -> [Text] -> BunWorkspaces
readBunWorkspaces root written =
  BunWorkspaces
    { workspaceRoot = root
    , listedDirs = mapMaybe listedDir listing
    , walkedGlobs = mapMaybe walkedGlob listing
    }
  where
    listing = map workspacesEntry $ filter isListing written

    isListing :: Text -> Bool
    isListing entry = Text.elem '\\' entry && even (Text.length (Text.takeWhile (== '!') entry))

    listedDir :: Text -> Maybe [Text]
    listedDir entry = do
      guard . not $ detectGlobSyntax entry
      segments <- relativeSegments $ fromPortable entry
      let (climbs, rest) = span (== "..") (normalizeSegments segments)
      pure $ take (length root - length climbs) root <> rest

    walkedGlob :: Text -> Maybe WalkedGlob
    walkedGlob entry = do
      guard $ detectGlobSyntax entry
      segments <- relativeSegments entry
      -- The pattern is @Path::join(&[user_pattern, b"package.json"])@. The walk
      -- goes up for each leading @..@, and then reads the directory at each
      -- component, even one without glob syntax.
      let (climbs, components) = span (== "..") . normalizeSegments $ segments <> ["package.json"]
      pure
        WalkedGlob
          { walkBase = take (length root - length climbs) root
          , walkComponents = zipWith readComponent components (map (Text.intercalate "/") (tails components))
          }

    -- fossa doesn't read an absolute entry.
    relativeSegments :: Text -> Maybe [Text]
    relativeSegments text = if Text.isPrefixOf "/" text then Nothing else Just (Text.splitOn "/" text)

-- | Whether a directory, other than the root, is one that a backslash entry
-- lists by its path or that one of their globs walks to.
bunWorkspaceMatches :: BunWorkspaces -> [Text] -> Bool
bunWorkspaceMatches BunWorkspaces{workspaceRoot, listedDirs, walkedGlobs} dir =
  dir /= workspaceRoot && (dir `elem` listedDirs || any walksTo walkedGlobs)
  where
    walksTo :: WalkedGlob -> Bool
    walksTo WalkedGlob{walkBase, walkComponents} =
      maybe False (walks walkComponents . (<> ["package.json"])) $ stripPrefix walkBase dir

-- | A glob as the walk reads it: it starts in the 'walkBase' directory and
-- matches each component below it in turn.
data WalkedGlob = WalkedGlob
  { walkBase :: [Text]
  , walkComponents :: [Component]
  }

-- | @SyntaxHint@: how the walk matches a name against a component.
data Component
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

-- | @GlobWalker::match_pattern_impl@ and @match_pattern_dir@, without the
-- names that Bun's walk skips.
walks :: [Component] -> [Text] -> Bool
walks components names = case (components, names) of
  ([], []) -> True
  (AnyDirectories : rest, _) ->
    walks rest names || case names of
      _ : more -> walks components more
      [] -> False
  (component : rest, name : more) -> takes component name && walks rest more
  _ -> False
  where
    takes :: Component -> Text -> Bool
    takes component name = case component of
      Exactly literal -> literal == name
      AnyName -> True
      AnyDirectories -> True
      EndsWith suffix -> Text.isSuffixOf suffix name
      Matches glob -> matchesPattern glob name
      MatchesNothing -> False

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
        [ (,False) . Literal <$> (char '\\' *> option '\\' (unescape <$> anySingle))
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
    classCharP = (char '\\' *> (unescape <$> anySingle)) <|> anySingle

-- | @unescape@ and @get_unicode@ in matcher.rs: the character that a @\\@
-- before it stands for.
unescape :: Char -> Char
unescape c = case c of
  'b' -> '\b'
  'n' -> '\n'
  'r' -> '\r'
  't' -> '\t'
  _ -> c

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
      (fromWritten, from) <- match minusNumber
      (toWritten, to) <- string ".." *> match minusNumber
      step <- stepP
      eof
      let width = if isPadded fromWritten || isPadded toWritten then max (Text.length fromWritten) (Text.length toWritten) else 0
      pure . BraceSequence from to step $ Numbers width (max (Text.length fromWritten) (Text.length toWritten))

    stepP :: Parser Integer
    stepP = option 1 (string ".." *> (max 1 . abs <$> minusNumber))

    -- The @number@ of @Sequence::read@ takes a @-@ but, unlike 'signed', no @+@.
    minusNumber :: Parser Integer
    minusNumber = option id (negate <$ char '-') <*> decimal

    isPadded :: Text -> Bool
    isPadded = isJust . parseMaybe (optional (char '-') *> char '0' *> satisfy isDigit *> takeRest :: Parser Text)

isAsciiLetter :: Char -> Bool
isAsciiLetter c = isAsciiLower c || isAsciiUpper c

-- | @Sequence::has@: whether the text is spelled like a value of the sequence.
sequenceHas :: BraceSequence -> Text -> Bool
sequenceHas braces text = case sequenceOf braces of
  Letters -> case Text.uncons text of
    Just (c, "") -> c /= '\\' && sequenceHasValue braces (toInteger (ord c))
    _ -> False
  Numbers width _ -> fromMaybe False $ do
    -- Rust's @parse::<i64>@ takes a @+@ or a @-@.
    value <- parseMaybe (signed (pure ()) decimal <* eof :: Parser Integer) text
    let digits = fromMaybe text (Text.stripPrefix "-" text)
        zeros = min (Text.length (Text.takeWhile (== '0') digits)) (Text.length digits - 1)
    guard . not $ Text.isPrefixOf "0" digits && Text.length digits > 1 && Text.length text /= width
    pure $
      sequenceHasValue braces value
        && not (value == 0 && Text.length digits < Text.length text)
        && (if zeros == 0 then Text.length text >= width else Text.length text == width)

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
matchesPattern (Pattern negated pieces) text = matchPieces pieces text Text.null /= negated

-- | Whether the pieces match the start of the text, and the continuation
-- matches what they leave.
matchPieces :: [Piece] -> Text -> (Text -> Bool) -> Bool
matchPieces pieces text continue = case pieces of
  [] -> continue text
  piece : rest -> matchPiece piece text (\after -> matchPieces rest after continue)

matchPiece :: Piece -> Text -> (Text -> Bool) -> Bool
matchPiece piece text continue = case piece of
  Literal c -> takesChar (== c)
  AnyChar -> takesChar (/= '/')
  Class negated ranges -> takesChar (\c -> any (\(low, high) -> low <= c && c <= high) ranges /= negated)
  Star -> any continue (inSegment text)
  Globstar -> continue text || any continue (afterSeparators text)
  GlobstarEnd -> any continue (Text.tails text)
  Group One alternatives -> anyAlternative alternatives text continue
  Group Optional alternatives -> continue text || anyAlternative alternatives text continue
  Group ZeroOrMore alternatives -> continue text || repeatFrom alternatives text
  Group OneOrMore alternatives -> repeatFrom alternatives text
  -- The @(@ of @!(a)@ stands for a @*@, and the group matches if that does
  -- and no alternative does, each followed by the rest of the pattern.
  Group NoneOf alternatives -> any continue (inSegment text) && not (anyAlternative alternatives text continue)
  Sequence braces ->
    (sequenceHasNothing braces && continue text)
      || any (\n -> let (taken, rest) = Text.splitAt n text in Text.length taken == n && sequenceHas braces taken && continue rest) [1 .. sequenceLongest braces]
  where
    takesChar :: (Char -> Bool) -> Bool
    takesChar accepts = maybe False (\(c, rest) -> accepts c && continue rest) (Text.uncons text)

    anyAlternative :: [[Piece]] -> Text -> (Text -> Bool) -> Bool
    anyAlternative alternatives from after = any (\alternative -> matchPieces alternative from after) alternatives

    -- A group repeats only after it has taken a character.
    repeatFrom :: [[Piece]] -> Text -> Bool
    repeatFrom alternatives from =
      anyAlternative alternatives from $ \after ->
        continue after || (Text.length after < Text.length from && repeatFrom alternatives after)

    -- The text with none to all of the characters of its first segment taken.
    inSegment :: Text -> [Text]
    inSegment chars =
      let (name, rest) = Text.break (== '/') chars
       in map (<> rest) (Text.tails name)

    -- The text after each of its @/@s.
    afterSeparators :: Text -> [Text]
    afterSeparators chars = case Text.uncons (Text.dropWhile (/= '/') chars) of
      Just (_, rest) -> rest : afterSeparators rest
      Nothing -> []

-- | @Sequence::has_nothing@: bash expands the @\\@ in a range like @{A..z}@
-- to nothing.
sequenceHasNothing :: BraceSequence -> Bool
sequenceHasNothing braces = case sequenceOf braces of
  Letters -> sequenceHasValue braces (toInteger (ord '\\'))
  Numbers _ _ -> False
