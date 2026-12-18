-- | Shared fixtures for the per-family root-detection specs.
module Discovery.Roots.RootsUtil (
  mkMarker,
) where

import Data.ByteString qualified as BS
import Path (Abs, Dir, File, Path, Rel, parent, toFilePath, (</>))
import Path.IO (createDirIfMissing)

-- | Create an (empty) marker file, making parent directories as needed.
mkMarker :: Path Abs Dir -> Path Rel File -> IO (Path Abs File)
mkMarker base rel = do
  let f = base </> rel
  createDirIfMissing True (parent f)
  BS.writeFile (toFilePath f) ""
  pure f
