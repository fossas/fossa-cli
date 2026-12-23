module Bun.WorkspacesReviewSpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.Foldable (for_)
import Data.List (sort)
import Data.String.Conversion (toText)
import Data.Text (Text)
import Data.Text.IO qualified as TIO
import Path (Abs, Dir, Path, stripProperPrefix, toFilePath)
import Strategy.Node (discover)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (</>))
import Test.Effect (itWithTempDir', shouldBe')
import Test.Hspec (Spec, describe)
import Types (
  DiscoveredProject (projectPath, projectType),
  DiscoveredProjectType (BunProjectType),
 )

-- bun.lock that Bun 1.5.0 (`bun install --lockfile-only`) wrote at the root
-- for ["pkgs\\*", ...] with pkgs/a as the only workspace.
rootLock :: Text
rootLock = "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"root\",\n      \"dependencies\": {\n        \"ms\": \"2.1.3\",\n      },\n    },\n    \"pkgs/a\": {\n      \"name\": \"a\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-number\": \"7.0.0\",\n      },\n    },\n  },\n  \"packages\": {\n    \"a\": [\"a@workspace:pkgs/a\"],\n\n    \"is-number\": [\"is-number@7.0.0\", \"\", {}, \"sha512-41Cifkg6e8TylSpdtTpeLVMqvSBEVzTttHvERD741+pnZ8ANv0004MRL43QKPDlK9cGvNp6NZWZUBlbGXYxxng==\"],\n\n    \"ms\": [\"ms@2.1.3\", \"\", {}, \"sha512-6FlzubTLZG3J2a/NVCAleEhjzq5oxgHyaCU9yYXvcLsvoVaHJq/s5xXI6/XXP6tz7R9xAOtHnSO/tXtF3WRTlA==\"],\n  }\n}\n"

-- bun.lock that Bun 1.5.0 wrote when run in the excluded directory: Bun treats
-- it as a standalone project, not a workspace of the root.
nestedLock :: Text -> Text
nestedLock name = "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"" <> name <> "\",\n      \"dependencies\": {\n        \"is-odd\": \"3.0.1\",\n      },\n    },\n  },\n  \"packages\": {\n    \"is-number\": [\"is-number@6.0.0\", \"\", {}, \"sha512-Wu1VHeILBK8KAWJUAiSZQX94GmOE45Rg6/538fKwiloUu21KncEkYGPqob2oSZ5mUT73vLGrHQjKw3KMPwfDzg==\"],\n\n    \"is-odd\": [\"is-odd@3.0.1\", \"\", { \"dependencies\": { \"is-number\": \"^6.0.0\" } }, \"sha512-CQpnWPrDwmP1+SMHXZhtLtJv90yiyVfluGsX5iNCVkrhQtU3TQHsUWPG9wkdk9Lgd5yNpAg9jQEo90CBaXgWMA==\"],\n  }\n}\n"

-- | A directory that Bun 1.5.0 does not make a workspace of the root, with its
-- own package.json and bun.lock. fossa before the fix reported it as its own
-- Bun project (is-odd 3.0.1, is-number 6.0.0); it must stay one.
data Standalone = Standalone
  { label :: String
  , rootWorkspaces :: Text
  , nestedDir :: FilePath
  , nestedManifest :: Text
  }

standalones :: [Standalone]
standalones =
  [ Standalone "excluded by \"!pkgs\\\\b\"" "[\"pkgs\\\\*\",\"!pkgs\\\\b\"]" "pkgs/b" "{\"name\":\"b\",\"version\":\"1.0.0\",\"dependencies\":{\"is-odd\":\"3.0.1\"}}"
  , Standalone "a dot directory that \"pkgs\\\\*\" does not match" "[\"pkgs\\\\*\"]" "pkgs/.b" "{\"name\":\"b\",\"version\":\"1.0.0\",\"dependencies\":{\"is-odd\":\"3.0.1\"}}"
  , Standalone "a package.json without a name under \"pkgs\\\\*\"" "[\"pkgs\\\\*\"]" "pkgs/b" "{\"version\":\"1.0.0\",\"dependencies\":{\"is-odd\":\"3.0.1\"}}"
  ]

writeFiles :: Path Abs Dir -> [(FilePath, Text)] -> IO ()
writeFiles dir files = for_ files $ \(rel, contents) -> do
  let path = toFilePath dir </> rel
  createDirectoryIfMissing True (takeDirectory path)
  TIO.writeFile path contents

spec :: Spec
spec = describe "Bun workspaces review" $ do
  for_ standalones $ \Standalone{label, rootWorkspaces, nestedDir, nestedManifest} ->
    itWithTempDir' ("keeps a standalone Bun project in " <> label) $ \dir -> do
      sendIO $
        writeFiles
          dir
          [ ("package.json", "{\"name\":\"root\",\"workspaces\":" <> rootWorkspaces <> ",\"dependencies\":{\"ms\":\"2.1.3\"}}")
          , ("bun.lock", rootLock)
          , ("pkgs/a/package.json", "{\"name\":\"a\",\"version\":\"1.0.0\",\"dependencies\":{\"is-number\":\"7.0.0\"}}")
          , (nestedDir </> "package.json", nestedManifest)
          , (nestedDir </> "bun.lock", nestedLock "b")
          ]
      projects <- discover dir
      elem (show BunProjectType, nestedDir <> "/") (map (describeProject dir) projects) `shouldBe'` True

  itWithTempDir' "folds the member of an absolute entry with escapes, \"<root>/apps/\\\\[id\\\\]/*\"" $ \dir -> do
    let root = toText (toFilePath dir)
    sendIO $
      writeFiles
        dir
        [ ("package.json", "{\"name\":\"root\",\"workspaces\":[\"" <> root <> "apps/\\\\[id\\\\]/*\"],\"dependencies\":{\"ms\":\"2.1.3\"}}")
        , ("bun.lock", "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"root\",\n      \"dependencies\": {\n        \"ms\": \"2.1.3\",\n      },\n    },\n    \"apps/[id]/web\": {\n      \"name\": \"a\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-number\": \"7.0.0\",\n      },\n    },\n  },\n  \"packages\": {\n    \"a\": [\"a@workspace:apps/[id]/web\"],\n\n    \"is-number\": [\"is-number@7.0.0\", \"\", {}, \"sha512-41Cifkg6e8TylSpdtTpeLVMqvSBEVzTttHvERD741+pnZ8ANv0004MRL43QKPDlK9cGvNp6NZWZUBlbGXYxxng==\"],\n\n    \"ms\": [\"ms@2.1.3\", \"\", {}, \"sha512-6FlzubTLZG3J2a/NVCAleEhjzq5oxgHyaCU9yYXvcLsvoVaHJq/s5xXI6/XXP6tz7R9xAOtHnSO/tXtF3WRTlA==\"],\n  }\n}\n")
        , ("apps/[id]/web/package.json", "{\"name\":\"a\",\"version\":\"1.0.0\",\"dependencies\":{\"is-number\":\"7.0.0\"}}")
        ]
    projects <- discover dir
    sort (map (describeProject dir) projects) `shouldBe'` [(show BunProjectType, ".")]

describeProject :: Path Abs Dir -> DiscoveredProject a -> (String, FilePath)
describeProject root project =
  ( show (projectType project)
  , maybe "." toFilePath (stripProperPrefix root (projectPath project))
  )
