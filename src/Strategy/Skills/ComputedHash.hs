-- | The content hash of an agent skill folder, as the skills CLI records it in
-- @skills-lock.json@ version 2
-- (<https://github.com/vercel-labs/skills/blob/main/src/skills/hash.ts>). Sparkle indexes skill
-- versions by this hash, so any difference here means an installed skill is never found.
module Strategy.Skills.ComputedHash (
  SkillFile (..),
  computedHash,
  skillFolderFiles,
  skillFolderHash,
) where

import Control.Effect.Diagnostics (Diagnostics, Has)
import Crypto.Hash (Digest, SHA256, hashlazy)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as BL
import Data.List (sortOn)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.String.Conversion (toText)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Effect.ReadFS (DirID, ReadFS, getIdentifier, listDir, readContentsBS)
import Path (Abs, Dir, File, Path, dirname, filename, toFilePath)
import System.FilePath (dropTrailingPathSeparator)

-- | A file of a skill folder.
data SkillFile = SkillFile
  { skillFilePath :: Text
  -- ^ The path relative to the skill folder, @/@-separated whatever the platform, because the
  -- path is part of the hash.
  , skillFileContent :: ByteString
  }
  deriving (Eq, Show)

-- | The hash of a skill folder's files, as lowercase hex.
--
-- Files the installer leaves out are skipped. The rest are sorted by the UTF-8 bytes of their
-- paths and each framed as @path NUL length NUL content@, with CRLF turned into LF in text files.
computedHash :: [SkillFile] -> Text
computedHash files = toText (show digest)
  where
    digest :: Digest SHA256
    digest =
      hashlazy
        . BL.fromChunks
        . concatMap frame
        . sortOn fst
        . map encode
        $ filter (not . isExcludedPath . skillFilePath) files
    encode SkillFile{skillFilePath, skillFileContent} =
      (encodeUtf8 skillFilePath, normalizeLineEndings skillFileContent)
    frame (path, content) = [path, "\0", BS8.pack (show (BS.length content)), "\0", content]

-- | The hash of the skill folder at the given path.
skillFolderHash :: (Has ReadFS sig m, Has Diagnostics sig m) => Path Abs Dir -> m Text
skillFolderHash = fmap computedHash . skillFolderFiles

-- | The files of the skill folder at the given path that the installer would write.
--
-- A symbolic link counts as what it points to, as the installer follows it. A link back to a
-- folder above it is skipped, as the installer skips it, so a loop ends.
skillFolderFiles :: (Has ReadFS sig m, Has Diagnostics sig m) => Path Abs Dir -> m [SkillFile]
skillFolderFiles = collect Set.empty ""
  where
    collect :: (Has ReadFS sig m, Has Diagnostics sig m) => Set DirID -> Text -> Path Abs Dir -> m [SkillFile]
    collect ancestors prefix dir = do
      dirId <- getIdentifier dir
      if Set.member dirId ancestors
        then pure []
        else do
          (dirs, files) <- listDir dir
          here <- traverse (readSkillFile prefix) (filter (not . isExcludedFileName . fileName) files)
          let inside = Set.insert dirId ancestors
              keptDirs = filter (not . isExcludedDirName . dirName) dirs
          nested <- traverse (\sub -> collect inside (prefix <> dirName sub <> "/") sub) keptDirs
          pure (here <> concat nested)

    readSkillFile :: (Has ReadFS sig m, Has Diagnostics sig m) => Text -> Path Abs File -> m SkillFile
    readSkillFile prefix file = SkillFile (prefix <> fileName file) <$> readContentsBS file

    fileName :: Path Abs File -> Text
    fileName = toText . toFilePath . filename

    dirName :: Path Abs Dir -> Text
    dirName = toText . dropTrailingPathSeparator . toFilePath . dirname

-- | Whether the installer leaves out the file at a path relative to the skill folder: an excluded
-- file name anywhere in the path, or an excluded folder name anywhere but its last part.
isExcludedPath :: Text -> Bool
isExcludedPath path = any isExcludedFileName parts || any isExcludedDirName (take (length parts - 1) parts)
  where
    parts = filter (not . Text.null) (Text.splitOn "/" path)

-- | The installer skips an entry with this name, file or folder.
isExcludedFileName :: Text -> Bool
isExcludedFileName = (== "metadata.json")

-- | The installer skips a folder with this name.
isExcludedDirName :: Text -> Bool
isExcludedDirName name = isExcludedFileName name || name `elem` [".git", "__pycache__", "__pypackages__"]

-- | A file is text when it has no NUL byte. Text files get each CRLF replaced by LF.
normalizeLineEndings :: ByteString -> ByteString
normalizeLineEndings content =
  if BS.elem 0 content
    then content
    else BS.intercalate "\n" (splitOnCrlf content)

splitOnCrlf :: ByteString -> [ByteString]
splitOnCrlf bytes =
  let (line, rest) = BS.breakSubstring "\r\n" bytes
   in if BS.null rest then [line] else line : splitOnCrlf (BS.drop 2 rest)
