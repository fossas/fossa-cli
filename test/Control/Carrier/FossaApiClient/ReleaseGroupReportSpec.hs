{-# LANGUAGE QuasiQuotes #-}

module Control.Carrier.FossaApiClient.ReleaseGroupReportSpec (spec) where

import App.Fossa.Config.Report (ReportOutputFormat (..))
import App.Fossa.Report.Attribution (Attribution)
import App.Types (LocatorType (LocatorTypeOther), ProjectRevision (..))
import Control.Carrier.Debug (IgnoreDebugC, ignoreDebug)
import Control.Carrier.Diagnostics (DiagnosticsC, runDiagnostics)
import Control.Carrier.FossaApiClient (FossaApiClientC, runFossaApiClient)
import Control.Carrier.FossaApiClient.Internal.FossaAPIV1 (isTemporaryFailure)
import Control.Carrier.Stack (StackC, runStack)
import Control.Concurrent.Async (withAsync)
import Control.Effect.FossaApiClient (getJobStatus, getLatestBuild, getReleaseGroupReleases, getReleaseGroupReport, queueReleaseGroupReport)
import Control.Exception (bracket)
import Data.Aeson (eitherDecode, eitherDecodeStrict, toJSON)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.String.Conversion (encodeUtf8, toString, toText)
import Data.Text (Text)
import Diag.Result (Result (..), renderFailure)
import Effect.Logger (renderIt)
import Fossa.API.CoreTypes (JobStatus (..), JobToken (..), QueuedReport (..), ReleaseGroupRelease (..), ReportId (..))
import Fossa.API.Types (ApiOpts (apiOptsUri))
import Network.HTTP.Types (Query, decodePath)
import Network.Socket (Family (AF_INET), SockAddr (SockAddrInet), Socket, SocketType (Stream), accept, bind, close, defaultProtocol, listen, socket, socketPort, tupleToHostAddress)
import Network.Socket.ByteString (recv, sendAll)
import ResultUtil (assertOnSuccess, expectFailure)
import Test.Fixtures qualified as Fixtures
import Test.Hspec (Spec, describe, it, shouldBe, shouldContain, shouldMatchList, shouldNotContain, shouldReturn)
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
    received <- newIORef []
    withAsync (traverse_ (respond listener received) responses) $ \_ -> do
      result <- runStack . runDiagnostics . ignoreDebug $ runFossaApiClient Fixtures.apiOpts{apiOptsUri = Just uri} call
      requests <- readIORef received
      pure (result, reverse requests)
  where
    respond :: Socket -> IORef [ByteString] -> ByteString -> IO ()
    respond listener received response =
      bracket (fst <$> accept listener) close $ \client -> do
        request <- recv client 65536
        modifyIORef' received (request :)
        sendAll client response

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

    it "sends the request only once, because each one starts a report" $ do
      (result, requests) <- callWith [httpResponse "502 Bad Gateway" [] "", ok queued] $ queueReleaseGroupReport 11 22 ReportJson
      expectFailure result
      length requests `shouldBe` 1

  describe "waiting for scans" $ do
    for_ [("archive", "example", "archive+42/example$123"), ("git", "github.com/example/project", "git+github.com/example/project$123")] $ \(fetcher, name, locator) ->
      it ("asks for a project of type " <> toString fetcher <> " by its locator") $ do
        let revision = ProjectRevision{projectName = name, projectRevision = "123", projectBranch = Nothing, projectGitRemote = Nothing}
        (_, requests) <- callWith [ok "{\"organizationId\":42}", ok "{}"] $ getLatestBuild revision (LocatorTypeOther fetcher)
        map (fst . target) (drop 1 requests) `shouldBe` [["api", "cli", locator, "latest_build"]]

    for_ [("null", False), ("0", True)] $ \(count, scanned) ->
      it ("reads a dependency count of " <> show count <> " as scanned: " <> show scanned) $ do
        (result, _) <- callWith [ok $ "[{\"id\":22,\"title\":\"release\",\"projects\":[],\"dependency_count\":" <> count <> "}]"] $ getReleaseGroupReleases 11
        assertOnSuccess result $ \_ releases -> map releaseGroupReleaseScanned releases `shouldBe` [scanned]

  describe "waiting for the report" $ do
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

    let isTemporary response = isTemporaryFailure . fst <$> callWith [response] (getJobStatus $ JobToken "job")
    for_
      [ ("a dropped connection", "", True)
      , ("a response that's cut short", "HTTP/1.1 200 OK\r\nContent-Length: 99\r\n\r\n{", True)
      , ("a 429", httpResponse "429 Too Many Requests" [] "", True)
      , ("a 503", httpResponse "503 Service Unavailable" [] "", True)
      , ("a 401", httpResponse "401 Unauthorized" [] "", False)
      , ("a 403", httpResponse "403 Forbidden" [] "", False)
      ]
      $ \(failure, response, temporary) ->
        it ((if temporary then "counts " else "doesn't count ") <> failure <> " as temporary") $
          isTemporary response `shouldReturn` temporary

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
