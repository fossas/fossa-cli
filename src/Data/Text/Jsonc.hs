module Data.Text.Jsonc (
  stripJsonc,
) where

import Data.Functor (void, ($>))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Void (Void)
import Text.Megaparsec (
  Parsec,
  anySingle,
  eof,
  lookAhead,
  many,
  manyTill,
  match,
  notFollowedBy,
  runParser,
  satisfy,
  skipMany,
  skipSome,
  takeWhile1P,
  takeWhileP,
  try,
  (<|>),
 )
import Text.Megaparsec.Char (char, string)
import Text.Megaparsec.Error (errorBundlePretty)

type Parser = Parsec Void Text

-- | Strip JSONC artifacts (single-line comments, block comments,
-- and trailing commas) from text, producing valid JSON.
--
-- Handles:
--
--   * @\/\/@ single-line comments (to end of line)
--   * @\/\* ... \*\/@ block comments
--   * Trailing commas before @}@ or @]@
--
-- Strings (delimited by @"@) are preserved verbatim, including
-- any comment-like or comma characters they contain.
stripJsonc :: Text -> Either String Text
stripJsonc input = case runParser jsoncParser "jsonc" input of
  Left err -> Left (errorBundlePretty err)
  Right chunks -> Right (Text.concat chunks)

-- | Parse the entire JSONC input into chunks of valid JSON text. Each kept
-- chunk is a slice of the input, so a large document is not copied one
-- character at a time.
jsoncParser :: Parser [Text]
jsoncParser = manyTill (kept <|> dropped) eof
  where
    kept :: Parser Text
    kept = fst <$> match (skipSome keptPart)

    dropped :: Parser Text
    dropped = lineComment <|> blockComment <|> trailingComma

    -- Anything but a comment or a trailing comma.
    keptPart :: Parser ()
    keptPart =
      quotedString
        <|> void (takeWhile1P Nothing (\c -> c /= '"' && c /= '/' && c /= ','))
        <|> (notFollowedBy (string "//" <|> string "/*") *> void (char '/'))
        <|> (notFollowedBy trailingComma *> void (char ','))

-- | Skip a JSON string literal, including any escaped quotes in it.
quotedString :: Parser ()
quotedString = char '"' *> skipMany (void (takeWhile1P Nothing (\c -> c /= '"' && c /= '\\')) <|> (char '\\' *> void anySingle)) <* char '"'

-- | Parse a @\/\/@ line comment and discard it.
lineComment :: Parser Text
lineComment = do
  _ <- try (string "//")
  _ <- takeWhileP Nothing (/= '\n')
  _ <- (char '\n' $> ()) <|> eof
  pure ""

-- | Parse a @\/\* ... \*\/@ block comment and discard it.
blockComment :: Parser Text
blockComment = do
  _ <- try (string "/*")
  _ <- manyTill anySingle (string "*/")
  pure ""

-- | Parse a trailing comma (comma followed by optional whitespace and
-- comments, then @}@ or @]@) and discard only the comma, preserving whitespace.
trailingComma :: Parser Text
trailingComma = do
  _ <- try $ do
    _ <- char ','
    _ <- lookAhead (many (whitespace <|> lineComment <|> blockComment) *> satisfy isClosingBracket)
    pure ()
  pure ""
  where
    whitespace :: Parser Text
    whitespace = takeWhile1P Nothing isJsonWhitespace

    isClosingBracket :: Char -> Bool
    isClosingBracket c = c == '}' || c == ']'

isJsonWhitespace :: Char -> Bool
isJsonWhitespace c = c == ' ' || c == '\t' || c == '\n' || c == '\r'
