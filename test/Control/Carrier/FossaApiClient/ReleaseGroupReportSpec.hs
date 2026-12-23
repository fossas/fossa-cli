{-# LANGUAGE QuasiQuotes #-}

module Control.Carrier.FossaApiClient.ReleaseGroupReportSpec (spec) where

import App.Fossa.Config.Report (ReportOutputFormat (..))
import App.Fossa.Report.Attribution (Attribution)
import Control.Carrier.Debug (IgnoreDebugC, ignoreDebug)
import Control.Carrier.Diagnostics (DiagnosticsC, runDiagnostics)
import Control.Carrier.FossaApiClient (FossaApiClientC, runFossaApiClient)
import Control.Carrier.Stack (StackC, runStack)
import Control.Concurrent.Async (wait, withAsync)
import Control.Effect.FossaApiClient (getJobStatus, getReleaseGroupReport, queueReleaseGroupReport)
import Control.Exception (bracket)
import Data.Aeson (eitherDecode, eitherDecodeStrict, toJSON)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS
import Data.Foldable (for_)
import Data.String.Conversion (encodeUtf8, toString, toText)
import Data.Text (Text)
import Diag.Result (Result (..), renderFailure)
import Effect.Logger (renderIt)
import Fossa.API.CoreTypes (JobStatus (..), JobToken (..), QueuedReport (..), ReportId (..))
import Fossa.API.Types (ApiOpts (apiOptsUri))
import Network.HTTP.Types (Query, decodePath)
import Network.Socket (Family (AF_INET), SockAddr (SockAddrInet), Socket, SocketType (Stream), accept, bind, close, defaultProtocol, listen, socket, socketPort, tupleToHostAddress)
import Network.Socket.ByteString (recv, sendAll)
import ResultUtil (assertOnSuccess, expectFailure)
import Test.Fixtures qualified as Fixtures
import Test.Hspec (Spec, describe, it, shouldBe, shouldContain, shouldMatchList, shouldNotContain)
import Text.RawString.QQ (r)
import Text.URI (mkURI)

-- | Run an API call against a local server that gives each response in turn.
-- Also returns the requests that the server received.
callWith :: [ByteString] -> FossaApiClientC (IgnoreDebugC (DiagnosticsC (StackC IO))) a -> IO (Result a, [ByteString])
callWith responses call =
  bracket (socket AF_INET Stream defaultProtocol) close $ \listener -> do
    bind listener . SockAddrInet 0 $ tupleToHostAddress (127, 0, 0, 1)
    listen listener 1
    port <- socketPort listener
    uri <- mkURI $ "http://127.0.0.1:" <> toText (show port)
    withAsync (traverse (respond listener) responses) $ \server -> do
      result <- runStack . runDiagnostics . ignoreDebug $ runFossaApiClient Fixtures.apiOpts{apiOptsUri = Just uri} call
      close listener
      requests <- wait server
      pure (result, requests)
  where
    respond :: Socket -> ByteString -> IO ByteString
    respond listener response =
      bracket (fst <$> accept listener) close $ \client ->
        recv client 65536 <* sendAll client response

ok :: ByteString -> ByteString
ok = httpResponse "200 OK" []

redirectTo :: ByteString -> ByteString
redirectTo url = httpResponse "302 Found" ["Location: " <> url] ""

httpResponse :: ByteString -> [ByteString] -> ByteString -> ByteString
httpResponse status headers body =
  BS.intercalate "\r\n" $
    ["HTTP/1.1 " <> status, "Connection: close", "Content-Length: " <> BS.pack (show $ BS.length body)] <> headers <> ["", body]

-- | The path and query of a request like @GET \/path?query HTTP\/1.1@.
target :: ByteString -> ([Text], Query)
target request = decodePath $ BS.words request !! 1

spec :: Spec
spec = describe "Release group reports" $ do
  describe "queueing" $ do
    for_ expectedFormats $ \(format, segment) ->
      it ("asks for " <> show format <> " as a download") $ do
        (result, requests) <- callWith [ok queued] $ queueReleaseGroupReport 11 22 format
        assertOnSuccess result $ \_ report -> report `shouldBe` QueuedReport (JobToken "job") (Just $ ReportId "report")
        let (path, query) = target $ BS.concat requests
        path `shouldBe` ["api", "v2", "project_group", "11", "release", "22", "attribution", segment]
        query `shouldContain` [("delivery", Just "download")]

    it "has an expected path for every report format" $
      map fst expectedFormats `shouldBe` [minBound .. maxBound]

    it "asks for the sections that `fossa report` prints in JSON" $ do
      (_, requests) <- callWith [ok queued] $ queueReleaseGroupReport 11 22 ReportJson
      snd (target $ BS.concat requests)
        `shouldMatchList` [ ("delivery", Just "download")
                          , ("includeDirectDependencies", Just "true")
                          , ("includeDeepDependencies", Just "true")
                          , ("includeHashAndVersionData", Just "true")
                          , ("dependencyInfoOptions[]", Just "PackageDownloadUrl")
                          , ("dependencyInfoOptions[]", Just "FullTextLicense")
                          , ("dependencyInfoOptions[]", Just "Copyrights")
                          , ("dependencyInfoOptions[]", Just "IssueNotes")
                          , ("dependencyInfoOptions[]", Just "DependencyPaths")
                          ]

  describe "waiting" $ do
    let statusOf body = fst <$> callWith [ok body] (getJobStatus $ JobToken "job")
        expectStatus status body = statusOf body >>= \result -> assertOnSuccess result $ \_ actual -> actual `shouldBe` status

    it "reads the status of the job" $ do
      expectStatus JobPending "{\"jobs\":{\"job\":{\"status\":\"created\"}}}"
      expectStatus JobPending "{\"jobs\":{\"job\":{\"status\":\"running\"}}}"
      expectStatus JobFinished "{\"jobs\":{\"job\":{\"status\":\"finished\"}}}"
      expectStatus JobFailed "{\"jobs\":{\"job\":{\"status\":\"failed\"}}}"

    it "waits for a job that FOSSA doesn't list yet" $
      expectStatus JobPending "{\"jobs\":{}}"

    it "fails on a status it doesn't know" $
      statusOf "{\"jobs\":{\"job\":{\"status\":\"paused\"}}}" >>= expectFailure

  describe "downloading" $ do
    let download format responses = callWith responses $ getReleaseGroupReport (ReportId "report") format
        signedUrl = "/storage/report?signature=signed-url-secret"

    it "prints JSON in the structure `fossa report` uses" $ do
      (result, _) <- download ReportJson [redirectTo signedUrl, ok storedJson]
      assertOnSuccess result $ \_ report ->
        eitherDecode (encodeUtf8 report) `shouldBe` (toJSON <$> eitherDecodeStrict @Attribution storedJson)

    it "prints other formats as they are" $ do
      (result, _) <- download ReportMarkdown [redirectTo signedUrl, ok "# Report"]
      assertOnSuccess result $ \_ report -> report `shouldBe` "# Report"

    it "keeps the API key from the signed URL" $ do
      (_, requests) <- download ReportMarkdown [redirectTo signedUrl, ok "# Report"]
      map (BS.isInfixOf "Bearer testApiKey") requests `shouldBe` [True, False]
      map (BS.isInfixOf "uthorization") requests `shouldBe` [True, False]

    it "keeps the signed URL out of errors" $ do
      (result, _) <- download ReportMarkdown [redirectTo signedUrl, httpResponse "403 Forbidden" [] "Request has expired"]
      case result of
        Success _ _ -> expectFailure result
        Failure warnings errors -> do
          let message = toString . renderIt $ renderFailure warnings errors "An issue occurred"
          message `shouldContain` "403"
          message `shouldNotContain` "signed-url-secret"

    it "fails when FOSSA answers with a web page" $ do
      (result, _) <- download ReportHTML [ok "<html></html>"]
      expectFailure result
  where
    queued = "{\"taskId\":\"job\",\"reportId\":\"report\"}"

expectedFormats :: [(ReportOutputFormat, Text)]
expectedFormats =
  [ (ReportCSV, "CSV")
  , (ReportCycloneDXJSON, "CYCLONEDX_JSON")
  , (ReportCycloneDXXML, "CYCLONEDX_XML")
  , (ReportHTML, "HTML")
  , (ReportJson, "JSON")
  , (ReportMarkdown, "MD")
  , (ReportPlainText, "TXT")
  , (ReportSpdx, "SPDX")
  , (ReportSpdxJSON, "SPDX_JSON")
  , (ReportSpdx3JSON, "SPDX3_JSON")
  ]

-- | This has fields that `fossa report` doesn't print, like @noticeMatches@.
storedJson :: ByteString
storedJson =
  [r|{
  "project": {"name": "example-title", "revision": "example-release-title"},
  "directDependencies": [
    {
      "package": "lodash",
      "source": "npm",
      "version": "4.17.21",
      "title": "lodash",
      "authors": [],
      "notes": [],
      "dependencyPaths": ["lodash"],
      "licenses": [{"name": "MIT", "attribution": "MIT License", "copyright": "OpenJS Foundation"}],
      "otherLicenses": []
    }
  ],
  "deepDependencies": [],
  "licenses": {"MIT": "MIT License"},
  "copyrightsByLicense": {"MIT": ["OpenJS Foundation"]},
  "noticeMatches": []
}|]
