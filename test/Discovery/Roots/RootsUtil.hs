-- | Shared fixtures for the per-family root-detection specs.
module Discovery.Roots.RootsUtil (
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
