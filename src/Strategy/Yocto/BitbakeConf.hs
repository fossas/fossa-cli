-- | Variable assignments in BitBake configuration files, such as a build's
-- @conf/bblayers.conf@ and a layer's @conf/layer.conf@.
--
-- Only the plain @VAR op "value"@ form is read. Lines that do anything else
-- (@include@, @require@, flag assignments, comments) are skipped, since the
-- variables the Yocto strategy reads are set with plain assignments.
module Strategy.Yocto.BitbakeConf (
  Assignment (..),
  parseAssignments,
  valuesOf,
) where

import Data.Char (isAlphaNum)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Void (Void)
import Text.Megaparsec (
  Parsec,
  between,
  choice,
  optional,
  parseMaybe,
  takeRest,
  takeWhile1P,
  takeWhileP,
  try,
  (<|>),
 )
import Text.Megaparsec.Char (char, hspace, hspace1, string)

-- | One @VAR op "value"@ line. The operator is not kept: callers collect every
-- value a variable is given.
data Assignment = Assignment
  { assignmentName :: Text
  , assignmentValue :: Text
  }
  deriving (Eq, Ord, Show)

type Parser = Parsec Void Text

-- | Every assignment in a BitBake configuration file, in order.
parseAssignments :: Text -> [Assignment]
parseAssignments = mapMaybe (parseMaybe assignment) . joinContinued . Text.lines

-- | The values given to @name@ directly or through its @append@ and @prepend@
-- overrides, in either override syntax.
valuesOf :: Text -> [Assignment] -> [Text]
valuesOf name = map assignmentValue . filter ((`elem` names) . assignmentName)
  where
    names = name : map (name <>) [":append", ":prepend", "_append", "_prepend"]

-- | Lines joined where a line ends in a backslash, as BitBake reads them.
joinContinued :: [Text] -> [Text]
joinContinued [] = []
joinContinued (line : rest) =
  case Text.stripSuffix "\\" (Text.stripEnd line) of
    Nothing -> line : joinContinued rest
    Just start -> case joinContinued rest of
      [] -> [start]
      (next : more) -> (start <> " " <> next) : more

-- | One @[export] VAR op "value"@ line, ignoring anything after the closing quote.
assignment :: Parser Assignment
assignment = do
  hspace
  _ <- optional . try $ string "export" *> hspace1
  name <- takeWhile1P (Just "variable name") isNameChar
  hspace
  _ <- choice (map (try . string) operators)
  hspace
  value <- quoted '"' <|> quoted '\''
  _ <- takeRest
  pure $ Assignment name value

-- | Longer operators first, so that @?=@ is not read as @?@ and @=@.
operators :: [Text]
operators = ["??=", "?=", ":=", "+=", "=+", ".=", "=.", "="]

-- | Names include override and variable-reference characters, so that
-- @BBLAYERS:append@ and @BBFILE_PRIORITY_meta-oe@ are each one name.
isNameChar :: Char -> Bool
isNameChar c = isAlphaNum c || c `elem` ("_-:${}/" :: String)

quoted :: Char -> Parser Text
quoted q = between (char q) (char q) $ takeWhileP (Just "value") (/= q)
