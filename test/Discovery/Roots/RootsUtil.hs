-- | Shared fixtures for the per-family root-detection specs.
module Discovery.Roots.RootsUtil (
  mkDir,
  mkFile,
  mkMarker,
) where

import Data.ByteString qualified as BS
import Path (Abs, Dir, File, Path, Rel, parent, toFilePath, (</>))
import Path.IO (createDirIfMissing)

-- | Create an (empty) marker file, making parent directories as needed.
mkMarker :: Path Abs Dir -> Path Rel File -> IO (Path Abs File)
mkMarker base rel = mkFile base rel ""

-- | Create a file with the given contents, making parent directories as
-- needed. Content-reading strategies are tested with real contents; the
-- empty-marker case is 'mkMarker'.
mkFile :: Path Abs Dir -> Path Rel File -> BS.ByteString -> IO (Path Abs File)
mkFile base rel contents = do
  let f = base </> rel
  createDirIfMissing True (parent f)
  BS.writeFile (toFilePath f) contents
  pure f

-- | Create a directory, including parents as needed. Directory-entry roots
-- (a @.repo@ peek, say) are tested with real directories.
mkDir :: Path Abs Dir -> Path Rel Dir -> IO (Path Abs Dir)
mkDir base rel = do
  let d = base </> rel
  createDirIfMissing True d
  pure d
