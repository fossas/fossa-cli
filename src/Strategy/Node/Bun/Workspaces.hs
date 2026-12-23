-- | How Bun reads the @workspaces@ entries of a root package.json.
--
-- Follows @WorkspaceMap::process_names_array@ in Bun 1.5.0
-- (@src/install/lockfile/Package/WorkspaceMap.rs@). It reads each entry with
-- @workspaces_entry@ (@src/install/PackageManager/workspace_selection.rs@),
-- walks an entry that 'detectGlobSyntax' calls a glob, and resolves any other
-- entry as a path after @from_portable@ (@src/paths/portable.rs@).
--
-- npm, Yarn and pnpm read a backslash differently, so only Bun projects use
-- this.
module Strategy.Node.Bun.Workspaces (
  bunWorkspaceGlob,
) where

import Control.Monad (guard)
import Data.Glob (Glob, unsafeGlobRel)
import Data.Maybe (fromMaybe)
import Data.String.Conversion (toString, toText)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Void (Void)
import Path (Rel)
import System.Info qualified as SysInfo
import Text.Megaparsec (
  Parsec,
  anySingle,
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

-- | The glob that fossa matches for a @workspaces@ entry of a Bun project.
--
-- Bun on Windows reads every @\\@ as a separator, and so does
-- "System.FilePattern" there, so the entry is left as written.
bunWorkspaceGlob :: Glob Rel -> Glob Rel
bunWorkspaceGlob glob =
  if SysInfo.os == "mingw32"
    then glob
    else unsafeGlobRel . toString . bunWorkspaceEntry $ toText glob

-- | A @workspaces@ entry as Bun reads it on macOS and Linux, spelled for
-- "System.FilePattern", which has no escapes and only @*@ and @**@ as syntax.
bunWorkspaceEntry :: Text -> Text
bunWorkspaceEntry written =
  if detectGlobSyntax entry
    then unescape entry
    else fromPortable entry
  where
    entry = workspacesEntry written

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

globChars :: Text -> [GlobChar]
globChars = fromMaybe [] . parseMaybe (many globChar <* eof)
  where
    globChar :: Parser GlobChar
    globChar = (char '\\' *> (Escaped <$> optional anySingle)) <|> (Plain <$> anySingle)

-- | @detect_glob_syntax@: a leading @!@, or an unescaped @*@, @{@, @[@, @?@,
-- @\@(@, @+(@ or @!(@.
detectGlobSyntax :: Text -> Bool
detectGlobSyntax text = Text.isPrefixOf "!" text || go (globChars text)
  where
    go :: [GlobChar] -> Bool
    go chars = case chars of
      Plain c : rest -> c `elem` ("*{[?" :: String) || (c `elem` ("@+!" :: String) && opensParen rest) || go rest
      Escaped _ : rest -> go rest
      [] -> False

    opensParen :: [GlobChar] -> Bool
    opensParen chars = case chars of
      Plain '(' : _ -> True
      _ -> False

-- | Bun's glob reads @\\c@ as @c@. "System.FilePattern" has no escapes, but
-- only @*@ is syntax to it, so @\\*@ is the one that stays.
unescape :: Text -> Text
unescape = Text.concat . map render . globChars
  where
    render :: GlobChar -> Text
    render globChar = case globChar of
      Plain c -> Text.singleton c
      Escaped (Just '*') -> "\\*"
      Escaped (Just c) -> Text.singleton c
      Escaped Nothing -> "\\"

-- | @from_portable@: a path that doesn't start with @/@ separates with @\\@
-- too, and a leading @\\@ is @./@.
fromPortable :: Text -> Text
fromPortable text =
  if Text.isPrefixOf "/" text
    then text
    else
      let slashed = Text.replace "\\" "/" text
       in if Text.isPrefixOf "/" slashed then "." <> slashed else slashed
