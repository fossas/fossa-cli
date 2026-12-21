{-# LANGUAGE GADTs #-}
{-# LANGUAGE QuasiQuotes #-}

module Python.PipSpec (spec) where

import Control.Carrier.Diagnostics (runDiagnostics)
import Control.Carrier.Simple (SimpleC, interpret)
import Control.Carrier.Stack (runStack)
import Control.Effect.Lift (Lift, sendIO)
import Data.ByteString.Lazy qualified as BL
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.String.Conversion (encodeUtf8)
import Data.Text (Text)
import Effect.Exec (CmdSuccess (..), Command (..), ExecF (..), Has)
import Path.IO (getCurrentDir)
import Strategy.Python.Pip (PackageMetadata (..), getPackages, pipShowParser)
import Text.Megaparsec (runParser)
import Text.RawString.QQ (r)

import Test.Hspec

expected :: [PackageMetadata]
expected =
  [ PackageMetadata "certifi" "2023.11.17" []
  , PackageMetadata "charset-normalizer" "3.3.2" []
  , PackageMetadata "idna" "3.4" []
  , PackageMetadata "requests" "2.31.0" ["certifi", "charset-normalizer", "idna", "urllib3"]
  , PackageMetadata "urllib3" "2.0.7" []
  ]

spec :: Spec
spec = do
  describe "parse" $
    it "should generate a list of packages" $ do
      runParser pipShowParser "" pipShow `shouldBe` Right expected

  describe "getPackages" $
    it "keeps the scanned directory off the interpreter's module path" $ do
      commands <- recordedPipCommands
      commands `shouldSatisfy` (not . null)
      commands `shouldSatisfy` all (\cmd -> Map.lookup "PYTHONSAFEPATH" (cmdEnvVars cmd) == Just "1")

-- | The commands 'getPackages' asks to run against a scanned directory, in order. pip's own output is
-- stubbed so that both @pip list@ and @pip show@ are reached without running an interpreter.
recordedPipCommands :: IO [Command]
recordedPipCommands = do
  scanDir <- getCurrentDir
  commands <- newIORef []
  _ <- runStack . runDiagnostics . recordingExec commands $ getPackages scanDir
  readIORef commands

-- | Interprets 'Effect.Exec.Exec' by recording the command and answering with 'stubbedOutput'.
recordingExec :: Has (Lift IO) sig m => IORef [Command] -> SimpleC ExecF m a -> m a
recordingExec commands = interpret $ \case
  Exec _ cmd _ -> do
    sendIO (modifyIORef' commands (<> [cmd]))
    pure (Right (CmdSuccess (stubbedOutput cmd) ""))

-- | What pip would print for the command: one installed package for @pip list --format=json@, and the
-- @pip show@ output below for everything else.
stubbedOutput :: Command -> BL.ByteString
stubbedOutput cmd
  | "list" `elem` cmdArgs cmd = "[{\"name\": \"requests\", \"version\": \"2.31.0\"}]"
  | otherwise = encodeUtf8 pipShow

pipShow :: Text
pipShow =
  [r|
Name: certifi
Version: 2023.11.17
Summary: Python package for providing Mozilla's CA Bundle.
Home-page: https://github.com/certifi/python-certifi
Author: Kenneth Reitz
Author-email: me@kennethreitz.com
License: MPL-2.0
Location: /envs/test-fossa-cli/lib/python3.10/site-packages
Requires:
Required-by: requests
---
Name: charset-normalizer
Version: 3.3.2
Summary: The Real First Universal Charset Detector. Open, modern and actively maintained alternative to Chardet.
Home-page: https://github.com/Ousret/charset_normalizer
Author: Ahmed TAHRI
Author-email: ahmed.tahri@cloudnursery.dev
License: MIT
Location: /envs/test-fossa-cli/lib/python3.10/site-packages
Requires:
Required-by: requests
---
Name: idna
Version: 3.4
Summary: Internationalized Domain Names in Applications (IDNA)
Home-page:
Author:
Author-email: Kim Davies <kim@cynosure.com.au>
License:
Location: /envs/test-fossa-cli/lib/python3.10/site-packages
Requires:
Required-by: requests
---
Name: requests
Version: 2.31.0
Summary: Python HTTP for Humans.
Home-page: https://requests.readthedocs.io
Author: Kenneth Reitz
Author-email: me@kennethreitz.org
License: Apache 2.0
Location: /envs/test-fossa-cli/lib/python3.10/site-packages
Requires: certifi, charset-normalizer, idna, urllib3
Required-by:
---
Name: urllib3
Version: 2.0.7
Summary: HTTP library with thread-safe connection pooling, file post, and more.
Home-page:
Author:
Author-email: Andrey Petrov <andrey.petrov@shazow.net>
License:
Location: /envs/test-fossa-cli/lib/python3.10/site-packages
Requires:
Required-by: requests
|]
