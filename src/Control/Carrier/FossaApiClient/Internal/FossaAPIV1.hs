{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UndecidableInstances #-}

module Control.Carrier.FossaApiClient.Internal.FossaAPIV1 (
  uploadAnalysis,
  uploadAnalysisWithFirstPartyLicenses,
  uploadContributors,
  uploadNativeContainerScan,
  mkMetadataOpts,
  fossaReq,
  getLatestBuild,
  getIssues,
  getOrganization,
  getAttribution,
  attributionEndpoint,
  getAnalyzedRevisions,
  getRevisionDependencyCacheStatus,
  getSignedFirstPartyScanURL,
  getSignedLicenseScanURL,
  getSignedURL,
  getProject,
  archiveUpload,
  archiveBuildUpload,
  sbomBuildUpload,
  assertUserDefinedBinaries,
  assertRevisionBinaries,
  licenseScanFinalize,
  licenseScanResultUpload,
  resolveUserDefinedBinary,
  resolveProjectDependencies,
  vsiCreateScan,
  vsiAddFilesToScan,
  vsiCompleteScan,
  vsiScanAnalysisStatus,
  vsiDownloadInferences,
  renderLocatorUrl,
  getEndpointVersion,
  firstPartyScanResultUpload,
  getUploadURLForPathDependency,
  finalizePathDependencyScan,
  alreadyAnalyzedPathRevision,
  getTokenType,
  getCustomBuildUploadPermissions,
  uploadAnalysisWorkflow,
  AnalysisService (..),
  APIClientEffs,
  FossaError (..),
  FossaPublicFacingError (..),
  SignInPageResponse (..),
  checkForSignInPage,
  isTemporaryFailure,

  -- * Reachability
  getReachabilityContentSignedUrl,
  getReachabilityBuildSignedUrl,
  uploadReachabilityContent,
  uploadReachabilityBuild,

  -- * Release Group
  deleteReleaseGroup,
  deleteReleaseGroupRelease,
  getReleaseGroups,
  getReleaseGroupReleases,
  resolveReleaseGroupRelease,
  updateReleaseGroupRelease,
  queueReleaseGroupReport,
  getJobStatus,
  getReleaseGroupReport,
  createReleaseGroup,
  createReleaseGroupRelease,

  -- * Policy
  getPolicies,

  -- * Team
  getTeams,
  addTeamProjects,

  -- * Project
  updateProject,
  getProjectV2,

  -- * Revision
  updateRevision,

  -- * Label
  getOrgLabels,
) where

import App.Docs (apiKeyUrl, fossaSslCertDocsUrl)
import App.Fossa.Config.Report
import App.Fossa.Config.Test (DiffRevision (DiffRevision))
import App.Fossa.Report.Attribution qualified as Attr
import App.Fossa.VSI.Fingerprint (Fingerprint, Raw)
import App.Fossa.VSI.Fingerprint qualified as Fingerprint
import App.Fossa.VSI.IAT.Types qualified as IAT
import App.Fossa.VSI.Types qualified as VSI
import App.Fossa.VendoredDependency (VendoredDependency (..), vendoredDepToLocator)
import App.Support (
  FossaEnvironment (FossaEnvironmentCloud),
  fossaEnvironment,
  reportCliBugErrorMsg,
  reportDefectMsg,
  reportDefectWithDebugBundle,
  reportFossaBugErrorMsg,
  reportNetworkErrorMsg,
  reportTransientErrorMsg,
  requestReportIfPersistsWithDebugBundle,
 )
import App.Types (
  ComponentUploadFileType (..),
  DependencyRebuild,
  FileUpload (FileUploadFullContent),
  LocatorType,
  Policy (..),
  ProjectMetadata (..),
  ProjectRevision (..),
  ReleaseGroupMetadata (releaseGroupName, releaseGroupRelease),
  ReleaseGroupReleaseRevision,
  locatorAPIText,
  uploadFileTypeToFetcherName,
 )
import App.Version (versionNumber)
import Codec.Compression.GZip qualified as GZIP
import Container.Types qualified as NativeContainer
import Control.Algebra (type (:+:))
import Control.Carrier.Empty.Maybe (Empty, EmptyC, runEmpty)
import Control.Effect.Debug (Debug, debugLog)
import Control.Effect.Diagnostics (Diagnostics, ToDiagnostic (..), context, errCtx, fatal, fatalOnSomeException', fatalText, fromMaybeText, tagError, warnOnErr, (<||>))
import Control.Effect.Empty (empty)
import Control.Effect.Lift (Lift, sendIO)
import Control.Exception (Exception (displayException), SomeException, evaluate, fromException, toException, try)
import Control.Monad (void, when)
import Control.Monad.IO.Class (MonadIO (..))
import Control.Retry (limitRetries)
import Data.Aeson (
  FromJSON (parseJSON),
  KeyValue ((.=)),
  ToJSON (toJSON),
  decodeStrict,
  encode,
  object,
  withObject,
  (.:),
 )
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Lazy (ByteString)
import Data.Data (Proxy (Proxy))
import Data.Error (SourceLocation, createBody, createEmptyBlock, getSourceLocation)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.String.Conversion (decodeUtf8, encodeUtf8, toStrict, toString, toText)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Typeable (cast)
import Data.Word (Word64, Word8)
import Diag.Result (ErrGroup (..), ErrWithStack (..), Result (..), SomeErr (..))
import Effect.Logger (
  AnsiStyle,
  Doc,
  Pretty (pretty),
  indent,
  newlinePreceding,
  newlineTrailing,
  renderIt,
  vsep,
  (<+>),
 )
import Errata (Errata (..), errataSimple)
import Fossa.API.Types (
  AnalysisWorkflowId,
  AnalysisWorkflowUpload (AnalysisWorkflowUpload),
  AnalyzedPathDependenciesResp,
  ApiOpts,
  Archive,
  ArchiveComponents (..),
  Build,
  Contributors,
  CustomBuildUploadPermissions,
  Issues,
  OrgId,
  Organization (Organization, orgRequiresFullFileUploads, orgSupportsIssueDiffs, organizationId),
  PathDependencyFinalizeReq (..),
  PathDependencyUpload,
  PathDependencyUploadReq (..),
  Project,
  RevisionDependencyCache,
  SignedURL (signedURL),
  SignedURLWithKey (surlwkKey, surlwkSignedURL),
  TokenTypeResponse,
  UploadResponse,
  chunkArchiveComponents,
  useApiOpts,
 )

import App.Fossa.Ficus.Types (FicusSnippetScanResults (..))
import Control.Effect.Reader
import Data.Foldable (traverse_)
import Data.List.Extra (chunk)
import Fossa.API.CoreTypes qualified as CoreTypes
import Network.HTTP.Client (responseStatus)
import Network.HTTP.Client qualified as C
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Client.Internal qualified as HTTP (Manager (mRetryableException))
import Network.HTTP.Req (
  DELETE (DELETE),
  GET (GET),
  HttpBody (..),
  HttpConfig (httpConfigAltManager, httpConfigCheckResponse, httpConfigRetryPolicy),
  HttpException (..),
  LbsResponse,
  MonadHttp (..),
  NoReqBody (NoReqBody),
  Option,
  PATCH (PATCH),
  POST (POST),
  PUT (PUT),
  ReqBodyBs (ReqBodyBs),
  ReqBodyFile (ReqBodyFile),
  ReqBodyJson (ReqBodyJson),
  Scheme (Https),
  Url,
  bsResponse,
  httpMethodName,
  ignoreResponse,
  jsonResponse,
  lbsResponse,
  renderUrl,
  reqCb,
  responseBody,
  responseTimeout,
  useURI,
  (/:),
  (=:),
 )
import Network.HTTP.Req qualified as Req
import Network.HTTP.Req.Extra (httpConfigRetryTimeouts)
import Network.HTTP.Types (statusCode)
import Network.HTTP.Types qualified as HTTP
import Network.TLS (TLSError (Error_Protocol), TLSException (HandshakeFailed))
import Parse.XML (FromXML (..), child, parseXML, xmlErrorPretty)
import Path (File, Path, Rel, toFilePath)
import Srclib.Types (
  FullSourceUnit,
  LicenseSourceUnit,
  Locator (..),
  SourceUnit,
  renderLocator,
 )
import System.FilePath (pathSeparator, splitDirectories)
import Text.URI qualified as URI

-- | Represents error emitted via FOSSA instance.
-- This data-shape corresponds to 'PublicFacingError' type in backend,
-- used for rendering errors from API endpoints, as well as FOSSA UI.
data FossaPublicFacingError = FossaPublicFacingError
  { fpeMessage :: Text
  , fpeUuid :: Text
  }
  deriving (Show, Eq, Ord)

instance FromJSON FossaPublicFacingError where
  parseJSON = withObject "FossaPublicFacingError" $ \v ->
    FossaPublicFacingError
      <$> v .: "message"
      <*> v .: "uuid"

newtype FossaReq m a = FossaReq {unFossaReq :: m a}
  deriving (Functor, Applicative, Monad, Algebra sig)

instance Has (Lift IO) sig m => MonadIO (FossaReq m) where
  liftIO = sendIO

setMgrFromReader :: Has (Reader HTTP.Manager) sig m => m HttpConfig
setMgrFromReader = do
  mgr <- ask
  pure
    httpConfigRetryTimeouts
      { httpConfigAltManager = Just mgr
      , httpConfigCheckResponse = checkResponseOrSignIn
      }

-- | An API request that was redirected to a sign-in page.
data SignInPageResponse = SignInPageResponse
  { signInRequested :: HTTP.Request
  , signInLanded :: HTTP.Request
  }
  deriving (Show)

instance Exception SignInPageResponse

-- | The default response check, then sign-in page detection.
checkResponseOrSignIn :: HTTP.Request -> HTTP.Response b -> BS.ByteString -> Maybe HTTP.HttpExceptionContent
checkResponseOrSignIn sent res preview =
  case httpConfigCheckResponse httpConfigRetryTimeouts sent res preview of
    Just hec -> Just hec
    Nothing -> checkForSignInPage sent res

-- | A redirect to a login page means the API key never arrived, usually
-- because a proxy stripped it. Matches the path, not @text\/html@, since
-- attribution reports legitimately return HTML.
checkForSignInPage :: HTTP.Request -> HTTP.Response b -> Maybe HTTP.HttpExceptionContent
checkForSignInPage sent res
  | redirected && "/login" `Text.isInfixOf` Text.toLower (decodeUtf8 $ HTTP.path landed) =
      Just . HTTP.InternalException . toException $ SignInPageResponse sent landed
  | otherwise = Nothing
  where
    -- Despite the name, this is the final request after redirects.
    landed :: HTTP.Request
    landed = HTTP.getOriginalRequest res

    redirected :: Bool
    redirected = HTTP.path landed /= HTTP.path sent || HTTP.host landed /= HTTP.host sent

type APIClientEffs sig m = (Has (Lift IO) sig m, Has Debug sig m, Has Diagnostics sig m, Has (Reader HTTP.Manager) sig m)

instance APIClientEffs sig m => MonadHttp (FossaReq m) where
  getHttpConfig = setMgrFromReader
  handleHttpException = FossaReq . fatal . mangleError

newtype FossaReqAllow401 m a = FossaReqAllow401 {unFossaReqAllow401 :: EmptyC m a}
  deriving (Functor, Applicative, Monad, Algebra (Empty :+: sig))

instance Has (Lift IO) sig m => MonadIO (FossaReqAllow401 m) where
  liftIO = sendIO

instance
  APIClientEffs sig m =>
  MonadHttp (FossaReqAllow401 m)
  where
  getHttpConfig = setMgrFromReader
  handleHttpException = FossaReqAllow401 . allow401
    where
      allow401 :: HttpException -> EmptyC m a
      allow401 err = maybe empty fatal (allow401' err)

data GetAnalyzedRevisionsBody = GetAnalyzedRevisionsBody
  { getAnalyzedRevisionsBodyLocators :: NonEmpty Text
  , getAnalyzedRevisionsBodyFullFileUploads :: Bool
  }
  deriving (Eq, Ord, Show)

instance ToJSON GetAnalyzedRevisionsBody where
  toJSON GetAnalyzedRevisionsBody{..} =
    object
      [ "locators" .= getAnalyzedRevisionsBodyLocators
      , "fullFileUploads" .= getAnalyzedRevisionsBodyFullFileUploads
      ]

data AnalysisService = Core | Sparkle
  deriving (Eq, Ord, Show)

fossaReq :: FossaReq m a -> m a
fossaReq = unFossaReq

fossaReqAllow401 :: FossaReqAllow401 m a -> EmptyC m a
fossaReqAllow401 = unFossaReqAllow401

-- allow401 is implemented due to the FOSSA API returning 401 status codes when we attempt to queue a build
-- that already exists. This function prevents us from erroring.
allow401' :: HttpException -> Maybe FossaError
allow401' err = case err of
  VanillaHttpException (HTTP.HttpExceptionRequest _ (HTTP.StatusCodeException resp _)) ->
    case HTTP.responseStatus resp of
      HTTP.Status 401 _ -> Nothing
      _ -> Just $ mangleError err
  _ -> Just $ mangleError err

-- Don't send any version if one doesn't exist
cliVersion :: Text
cliVersion = fromMaybe "" versionNumber

uploadUrl :: Url scheme -> Url scheme
uploadUrl baseurl = baseurl /: "api" /: "builds" /: "custom"

uploadWithFirstPartyUrl :: Url scheme -> Url scheme
uploadWithFirstPartyUrl baseurl = baseurl /: "api" /: "builds" /: "custom_with_first_party"

-- | This renders an organization + locator into a path piece for the fossa API
renderLocatorUrl :: OrgId -> Locator -> Text
renderLocatorUrl orgId Locator{..} =
  locatorFetcher <> "+" <> organization <> normalizeGitProjectName locatorProject <> "$" <> fromMaybe "" locatorRevision
  where
    -- Git locators are the only ones without an organization.
    organization = if locatorFetcher == "git" then "" else toText (show orgId) <> "/"

-- | The fossa backend treats http git locators in a specific way for the issues and builds endpoints.
-- This normalizes a project name to conform to what the API expects
normalizeGitProjectName :: Text -> Text
normalizeGitProjectName project
  | "http" `Text.isPrefixOf` project = dropPrefix "http://" . dropPrefix "https://" . dropSuffix ".git" $ project
  | otherwise = project
  where
    -- like Text.stripPrefix, but with a non-Maybe result (defaults to the original text)
    dropPrefix :: Text -> Text -> Text
    dropPrefix pre txt = fromMaybe txt (Text.stripPrefix pre txt)

    -- like Text.stripSuffix, but with a non-Maybe result (defaults to the original text)
    dropSuffix :: Text -> Text -> Text
    dropSuffix suf txt = fromMaybe txt (Text.stripSuffix suf txt)

responseTimeoutSeconds :: Int -> Option scheme
responseTimeoutSeconds sec = responseTimeout $ sec * 1_000_000

data FossaError
  = JsonDeserializeError String
  | InternalException SomeException
  | BackendPublicFacingError HTTP.Status FossaPublicFacingError
  | InvalidUrlError String String
  | StatusCodeError HTTP.Request (HTTP.Response ())
  | TooManyRedirectsError [(HTTP.Request, HTTP.Response ByteString)]
  | OverlongHeadersError HTTP.Request
  | ResponseTimeoutError HTTP.Request
  | ConnectionTimeoutError HTTP.Request
  | ConnectionFailureError HTTP.Request SomeException
  | InvalidStatusLineError HTTP.Request String
  | InvalidResponseHeaderError HTTP.Request String
  | InvalidRequestHeaderError HTTP.Request String
  | ProxyConnectError HTTP.Request String Int HTTP.Status
  | NoResponseDataError HTTP.Request
  | TlsNotSupportedError HTTP.Request
  | WrongRequestBodyStreamSizeError HTTP.Request Word64 Word64
  | ResponseBodyTooShortError HTTP.Request Word64 Word64
  | InvalidChunkHeadersError HTTP.Request
  | IncompleteHeadersError HTTP.Request
  | InvalidDestinationHostError HTTP.Request
  | HttpZlibError HTTP.Request String
  | InvalidProxyEnvironmentVariableError HTTP.Request Text Text
  | ConnectionClosedError HTTP.Request
  | InvalidProxySettingsError HTTP.Request Text
  | SignInPageError SignInPageResponse
  deriving (Show)

instance ToDiagnostic FossaError where
  renderDiagnostic :: FossaError -> Errata
  renderDiagnostic = \case
    InternalException exception -> do
      let header = "A socket-level error occurred when accessing the FOSSA API"
          content =
            renderIt $
              vsep
                [ indent 2 $ pretty . displayException $ exception
                , ""
                , "These errors are usually related to TLS issues or the host being unreachable."
                ]
          help = "For troubleshooting steps with TLS issues, please refer to the provided documentation"
          support = renderIt reportDefectMsg
          body = createBody (Just content) (Just fossaSslCertDocsUrl) (Just support) (Just help) Nothing
      Errata (Just header) [] (Just body)
    JsonDeserializeError err -> do
      let header = "An error occurred when deserializing a response from the FOSSA API: " <> toText err
      Errata (Just header) [] Nothing
    SignInPageError SignInPageResponse{..} -> do
      let header = "The FOSSA endpoint returned a sign-in page instead of API data"
          content = renderIt $ newlineTrailing "Response:" <+> renderRequest signInLanded
          help = "Check whether a proxy between this machine and FOSSA strips the Authorization header."
          ctx = "Provided request: " <> renderIt (renderRequest signInRequested)
          body = createBody (Just content) Nothing (Just $ renderIt requestReportIfPersistsWithDebugBundle) (Just help) (Just ctx)
      Errata (Just header) [] (Just body)
    BackendPublicFacingError status pfe -> do
      let header = fpeMessage pfe
          content = "Error UUID from API: " <> fpeUuid pfe
          support = (renderIt reportDefectMsg) <> ". Please include the error UUID in your request."
          isUnauthorized = statusCode status == 401
          documentation = if isUnauthorized then Just apiKeyUrl else Nothing
          help =
            if isUnauthorized
              then Just "Ensure that you are using a valid FOSSA_API_KEY. Refer to the provided documentation for guidance on how to generate and retrieve your API key."
              else Nothing
          body = createBody (Just content) documentation (Just support) help Nothing
      Errata (Just header) [] (Just body)
    InvalidUrlError url reason -> do
      let header = "The URL provided is invalid"
          content = "Reason: " <> toText reason
          ctx = "Provided: " <> toText url
          body = createBody (Just content) Nothing (Just $ renderIt reportDefectMsg) Nothing (Just ctx)
      Errata (Just header) [] (Just body)
    StatusCodeError ereq eres ->
      case statusCode $ responseStatus eres of
        403 -> do
          let header = "The endpoint returned status code 403"
              content =
                renderIt $
                  vsep
                    [ newlineTrailing "Response:" <+> renderResponse eres
                    , "Typically, this status code indicates an authentication problem with the API."
                    , "However, FOSSA reports invalid API keys using a different mechanism;"
                    , "this likely means that some other service on your network intercepted the request"
                    , "and reported this status code. This might be a proxy or some other network appliance."
                    , ""
                    , reportNetworkErrorMsg
                    ]
              ctx = "Provided request: " <> renderIt (renderRequest ereq)
              body = createBody (Just content) Nothing (Just $ renderIt requestReportIfPersistsWithDebugBundle) Nothing (Just ctx)
          Errata (Just header) [] (Just body)
        other -> do
          let header = "The FOSSA endpoint returned an unexpected status code: " <> toText other
              content =
                renderIt $
                  vsep
                    [ newlineTrailing "Response:" <+> renderResponse eres
                    , "While HTTP responses typically come from the FOSSA API, it's also possible that some other device on the network sent this response."
                    , reportTransientErrorMsg
                    ]
              help = "HTTP status codes - https://developer.mozilla.org/en-US/docs/Web/HTTP/Status"
              ctx = "Request: " <> renderIt (renderRequest ereq)
              body = createBody (Just content) Nothing (Just $ renderIt requestReportIfPersistsWithDebugBundle) (Just help) (Just ctx)
          Errata (Just header) [] (Just body)
    TooManyRedirectsError txns -> do
      let header = "Too many redirects were encountered when communicating with the FOSSA endpoint"
          content =
            renderIt $
              vsep
                [ "Network request log:"
                , vsep (fmap (\(ereq, eres) -> indent 2 $ renderRequestResponse ereq eres) txns)
                , newlinePreceding reportNetworkErrorMsg
                ]
          body = createBody (Just content) Nothing (Just $ renderIt requestReportIfPersistsWithDebugBundle) Nothing Nothing
      Errata (Just header) [] (Just body)
    OverlongHeadersError ereq -> do
      let header = "The HTTP headers provided by the server were too long"
          ctx = "Request: " <> renderIt (renderRequest ereq)
          body = createBody Nothing Nothing (Just $ renderIt requestReportIfPersistsWithDebugBundle) Nothing (Just ctx)
      Errata (Just header) [] (Just body)
    ResponseTimeoutError ereq -> do
      let header = "A connection to the FOSSA endpoint was established, but the service took too long to respond"
          ctx = "Request: " <> renderIt (renderRequest ereq)
          body = createBody Nothing Nothing (Just $ renderIt requestReportIfPersistsWithDebugBundle) Nothing (Just ctx)
      Errata (Just header) [] (Just body)
    ConnectionTimeoutError ereq -> do
      let header = "The request to the FOSSA endpoint took too long to send"
          content =
            renderIt $
              vsep
                [ "This typically means that the CLI is being asked to send too much data"
                , "with the current network speed (for example, uploading large archives),"
                , "although this can also be a transient error caused by congested"
                , "networking conditions between the CLI and the FOSSA API."
                ]
          help = "To reduce the likelihood of this error, ensure that only data you really need FOSSA to scan is being uploaded"
          ctx = "Request: " <> renderIt (renderRequest ereq)
          body = createBody (Just content) Nothing (Just $ renderIt requestReportIfPersistsWithDebugBundle) (Just help) (Just ctx)
      Errata (Just header) [] (Just body)
    ConnectionFailureError ereq err -> do
      let header = "Connecting to the FOSSA endpoint failed"
          content =
            renderIt $
              vsep
                [ "Error:" <+> pretty (displayException err)
                , newlinePreceding reportNetworkErrorMsg
                ]
          ctx = "Request: " <> renderIt (renderRequest ereq)
          body = createBody (Just content) Nothing (Just $ renderIt requestReportIfPersistsWithDebugBundle) Nothing (Just ctx)
      Errata (Just header) [] (Just body)
    InvalidStatusLineError ereq status -> do
      let header = "The FOSSA endpoint returned a status that could not be parsed"
          content =
            renderIt $
              vsep
                [ "Status:" <+> pretty status
                , newlinePreceding $ reportFossaBugErrorMsg $ fossaEnvironment ereq
                ]
          ctx = "Request: " <> renderIt (renderRequest ereq)
          body = createBody (Just content) Nothing (Just $ renderIt requestReportIfPersistsWithDebugBundle) Nothing (Just ctx)
      Errata (Just header) [] (Just body)
    InvalidResponseHeaderError ereq header -> do
      let errHeader = "The FOSSA endpoint returned a header which could not be parsed"
          content =
            renderIt $
              vsep
                [ "Header:" <+> pretty header
                , newlinePreceding $ reportFossaBugErrorMsg $ fossaEnvironment ereq
                ]
          ctx = "Request: " <> renderIt (renderRequest ereq)
          body = createBody (Just content) Nothing (Just $ renderIt requestReportIfPersistsWithDebugBundle) Nothing (Just ctx)
      Errata (Just errHeader) [] (Just body)
    InvalidRequestHeaderError ereq header -> do
      let errHeader = "The FOSSA CLI provided a header which was not HTTP compliant"
          content =
            renderIt $
              vsep
                [ "Header:" <+> pretty header
                , reportCliBugErrorMsg
                ]
          ctx = "Request: " <> renderIt (renderRequest ereq)
          body = createBody (Just content) Nothing (Just $ renderIt requestReportIfPersistsWithDebugBundle) Nothing (Just ctx)
      Errata (Just errHeader) [] (Just body)
    ProxyConnectError ereq host port status -> do
      let header = "The FOSSA CLI provided a header which was not HTTP compliant"
          content =
            renderIt $
              vsep
                [ "Proxy:"
                , indent 2 "Server:" <+> pretty host <+> ":" <> pretty port
                , indent 2 "Status:" <+> pretty (HTTP.statusCode status)
                , newlinePreceding reportNetworkErrorMsg
                ]
          ctx = "Request: " <> renderIt (renderRequest ereq)
          body = createBody (Just content) Nothing (Just $ renderIt requestReportIfPersistsWithDebugBundle) Nothing (Just ctx)
      Errata (Just header) [] (Just body)
    NoResponseDataError ereq -> do
      let header = "The connection to the FOSSA endpoint was closed without a response"
          content = renderIt $ reportFossaBugErrorMsg $ fossaEnvironment ereq
          ctx = "Request: " <> renderIt (renderRequest ereq)
          body = createBody (Just content) Nothing (Just $ renderIt requestReportIfPersistsWithDebugBundle) Nothing (Just ctx)
      Errata (Just header) [] (Just body)
    TlsNotSupportedError ereq -> do
      let header = "The FOSSA endpoint reported that it does not support TLS connections"
          ctx = renderIt $ renderRequest ereq
          (content, support, maybeHelp) =
            if fossaEnvironment ereq == FossaEnvironmentCloud
              then
                ( renderIt $
                    vsep
                      [ "This request is connecting to FOSSA's cloud environment, which only supports TLS connections."
                      , newlinePreceding reportNetworkErrorMsg
                      ]
                , renderIt requestReportIfPersistsWithDebugBundle
                , Nothing
                )
              else
                ( renderIt $ vsep ["This request is not connecting to FOSSA's cloud environment, so this is up to the FOSSA administrators in your organization."]
                , renderIt reportDefectWithDebugBundle
                , Just "Try again with an `http://` URL. The FOSSA endpoint URL may be specified in `.fossa.yml` or with the `-e` or `--endpoint` arguments"
                )
          body = createBody (Just content) Nothing (Just support) maybeHelp (Just ctx)
      Errata (Just header) [] (Just body)
    WrongRequestBodyStreamSizeError ereq expect got -> do
      let header = "The FOSSA CLI did not provide a request body with the correct length"
          ctx = "Request: " <> renderIt (renderRequest ereq)
          content =
            renderIt $
              vsep
                [ "Expected size (bytes):" <+> pretty (show expect)
                , "Actual size (bytes):" <+> pretty (show got)
                , newlinePreceding reportCliBugErrorMsg
                ]
          body = createBody (Just content) Nothing (Just $ renderIt requestReportIfPersistsWithDebugBundle) Nothing (Just ctx)
      Errata (Just header) [] (Just body)
    ResponseBodyTooShortError ereq expect got -> do
      let header = "The FOSSA CLI did not provide a request body with the correct length"
          ctx = "Request: " <> renderIt (renderRequest ereq)
          content =
            renderIt $
              vsep
                [ "Expected size (bytes):" <+> pretty (show expect)
                , "Actual size (bytes):" <+> pretty (show got)
                , newlinePreceding $ reportFossaBugErrorMsg $ fossaEnvironment ereq
                ]
          body = createBody (Just content) Nothing (Just $ renderIt requestReportIfPersistsWithDebugBundle) Nothing (Just ctx)
      Errata (Just header) [] (Just body)
    InvalidChunkHeadersError ereq -> do
      let header = "The FOSSA endpoint provided a chunked response but it had invalid headers"
          ctx = "Request: " <> renderIt (renderRequest ereq)
          content = renderIt $ reportFossaBugErrorMsg $ fossaEnvironment ereq
          body = createBody (Just content) Nothing (Just $ renderIt requestReportIfPersistsWithDebugBundle) Nothing (Just ctx)
      Errata (Just header) [] (Just body)
    IncompleteHeadersError ereq -> do
      let header = "The FOSSA endpoint returned an incomplete set of headers"
          ctx = "Request: " <> renderIt (renderRequest ereq)
          content = renderIt $ reportFossaBugErrorMsg $ fossaEnvironment ereq
          body = createBody (Just content) Nothing (Just $ renderIt requestReportIfPersistsWithDebugBundle) Nothing (Just ctx)
      Errata (Just header) [] (Just body)
    InvalidDestinationHostError ereq -> do
      let header = "The host provided as the FOSSA CLI endpoint is invalid"
          ctx = "Request: " <> renderIt (renderRequest ereq)
          body = createBody Nothing Nothing (Just $ renderIt reportDefectMsg) Nothing (Just ctx)
      Errata (Just header) [] (Just body)
    HttpZlibError ereq msg -> do
      let header = "The FOSSA endpoint provided a response body that was unable to decompress"
          ctx = "Request: " <> renderIt (renderRequest ereq)
          content =
            renderIt $
              vsep
                [ "Decompression error:" <+> pretty msg
                , newlinePreceding reportNetworkErrorMsg
                ]
          body = createBody (Just content) Nothing (Just $ renderIt requestReportIfPersistsWithDebugBundle) Nothing (Just ctx)
      Errata (Just header) [] (Just body)
    InvalidProxyEnvironmentVariableError ereq var val -> do
      let header = "A provided environment variable used to configure the proxy connection is invalid"
          ctx = "Request: " <> renderIt (renderRequest ereq)
          content =
            renderIt $
              vsep
                [ indent 2 "Environment variable:"
                , indent 4 "Name:" <+> pretty var
                , indent 4 "Value:" <+> pretty val
                ]
          body = createBody (Just content) Nothing (Just $ renderIt reportDefectMsg) Nothing (Just ctx)
      Errata (Just header) [] (Just body)
    ConnectionClosedError ereq -> do
      let header = "FOSSA CLI attempted to reuse a connection that was closed"
          ctx = "Request: " <> renderIt (renderRequest ereq)
          content = renderIt reportCliBugErrorMsg
          body = createBody (Just content) Nothing (Just $ renderIt requestReportIfPersistsWithDebugBundle) Nothing (Just ctx)
      Errata (Just header) [] (Just body)
    InvalidProxySettingsError ereq msg -> do
      let header = "The proxy settings provided were not valid"
          ctx = "Request: " <> renderIt (renderRequest ereq)
          content = "Proxy settings:" <> msg
          body = createBody (Just content) Nothing (Just $ renderIt reportDefectMsg) Nothing (Just ctx)
      Errata (Just header) [] (Just body)

containerUploadUrl :: AnalysisService -> Url scheme -> Url scheme
containerUploadUrl service baseurl =
  case service of
    Core -> baseurl /: "api" /: "container" /: "upload"
    Sparkle -> baseurl /: "api" /: "proxy" /: "analysis" /: "api" /: "container" /: "upload"

uploadNativeContainerScan ::
  (Has (Lift IO) sig m, Has Debug sig m, Has Diagnostics sig m, Has (Reader HTTP.Manager) sig m) =>
  ApiOpts ->
  ProjectRevision ->
  ProjectMetadata ->
  NativeContainer.ContainerScan ->
  m UploadResponse
uploadNativeContainerScan apiOpts ProjectRevision{..} metadata scan =
  context "Upload Container Scan" . fossaReq $ do
    (baseUrl, baseOpts) <- useApiOpts apiOpts
    let locator = renderLocator $ Locator "custom" projectName (Just projectRevision)
        opts =
          baseOpts
            <> "locator" =: locator
            <> "cliVersion" =: cliVersion
            <> "managedBuild" =: True
            <> maybe mempty ("branch" =:) projectBranch
            <> "scanType" =: ("native" :: Text)
            <> mkMetadataOpts metadata projectName

    resp <- uploadToSparkle baseUrl opts <||> uploadToCore baseUrl opts
    pure $ responseBody resp
  where
    uploadScan url opts containerScan = req POST url (ReqBodyJson containerScan) jsonResponse opts
    sparkleAnalysisUrl = containerUploadUrl Sparkle
    coreAnalysisUrl = containerUploadUrl Core
    uploadToSparkle baseUrl opts =
      warnOnErr @Text "Container scan upload to new analysis service failed, falling back to core analysis."
        . errCtx ("Upload to new analysis service at " <> renderUrl (sparkleAnalysisUrl baseUrl))
        $ uploadScan (sparkleAnalysisUrl baseUrl) opts scan
    uploadToCore baseUrl opts = context "Upload to CORE analysis service" $ uploadScan (coreAnalysisUrl baseUrl) opts scan

-- | Replacement for @Data.HTTP.Req.req@ that additionally logs information about a request in a debug bundle.
req ::
  forall method body sig m scheme b.
  ( Req.HttpBodyAllowed (Req.AllowsBody method) (Req.ProvidesBody body)
  , MonadHttp m
  , Has Diagnostics sig m
  , Has Debug sig m
  , Req.HttpMethod method
  , HttpBody body
  , Req.HttpResponse b
  ) =>
  method ->
  Url scheme ->
  body ->
  Proxy b ->
  Option scheme ->
  m b
req method url body resp scheme = context "Calling FOSSA API" $
  do
    debugLog $ decodeUtf8 (httpMethodName (Proxy :: Proxy method)) <> " " <> renderUrl url
    Req.req method url body resp scheme

uploadAnalysis ::
  APIClientEffs sig m =>
  ApiOpts ->
  ProjectRevision ->
  ProjectMetadata ->
  [SourceUnit] ->
  Maybe FicusSnippetScanResults ->
  m UploadResponse
uploadAnalysis apiOpts ProjectRevision{..} metadata sourceUnits ficusResults = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts

  let opts =
        "locator"
          =: renderLocator (Locator "custom" projectName (Just projectRevision))
          <> "cliVersion"
            =: cliVersion
          <> "managedBuild"
            =: True
          <> mkMetadataOpts metadata projectName
          -- Don't include branch if it doesn't exist, core may not handle empty string properly.
          <> maybe mempty ("branch" =:) projectBranch
          -- Core stores the repository the remote names when the project has none.
          <> maybe mempty ("gitRemote" =:) projectGitRemote
          -- Don't include snippetAnalysisId if it doesn't exist, core may not handle empty string properly.
          <> maybe mempty (("snippetAnalysisId" =:) . ficusSnippetScanResultsAnalysisId) ficusResults
  resp <- req POST (uploadUrl baseUrl) (ReqBodyJson sourceUnits) jsonResponse (baseOpts <> opts)
  pure (responseBody resp)

customUploadPermissionUrl :: Url scheme -> Url scheme
customUploadPermissionUrl baseurl = baseurl /: "api" /: "cli" /: "custom_build_permissions"

getCustomBuildUploadPermissions ::
  APIClientEffs sig m =>
  ApiOpts ->
  ProjectRevision ->
  ProjectMetadata ->
  m CustomBuildUploadPermissions
getCustomBuildUploadPermissions apiOpts ProjectRevision{..} metadata = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts

  let opts =
        "locator"
          =: renderLocator (Locator "custom" projectName (Just projectRevision))
          <> "cliVersion"
            =: cliVersion
          <> "managedBuild"
            =: True
          <> mkMetadataOpts metadata projectName
          -- Don't include branch if it doesn't exist, core may not handle empty string properly.
          <> maybe mempty ("branch" =:) projectBranch
  resp <- req GET (customUploadPermissionUrl baseUrl) (NoReqBody) jsonResponse (baseOpts <> opts)
  pure (responseBody resp)

uploadAnalysisWithFirstPartyLicenses ::
  APIClientEffs sig m => -- (Has (Lift IO) sig m, Has Debug sig m, Has Diagnostics sig m) =>
  ApiOpts ->
  ProjectRevision ->
  ProjectMetadata ->
  FileUpload ->
  Maybe FicusSnippetScanResults ->
  m UploadResponse
uploadAnalysisWithFirstPartyLicenses apiOpts ProjectRevision{..} metadata uploadKind ficusResults = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts

  let opts =
        "locator"
          =: renderLocator (Locator "custom" projectName (Just projectRevision))
          <> "cliVersion"
            =: cliVersion
          <> "managedBuild"
            =: True
          <> "cliLicenseScanType"
            =: toText uploadKind
          <> mkMetadataOpts metadata projectName
          <> maybe mempty ("branch" =:) projectBranch
          -- Core stores the repository the remote names when the project has none.
          <> maybe mempty ("gitRemote" =:) projectGitRemote
          -- Don't include snippetAnalysisId if it doesn't exist, core may not handle empty string properly.
          <> maybe mempty (("snippetAnalysisId" =:) . ficusSnippetScanResultsAnalysisId) ficusResults
  resp <- req POST (uploadWithFirstPartyUrl baseUrl) (NoReqBody) jsonResponse (baseOpts <> opts)
  pure (responseBody resp)

mkMetadataOpts :: ProjectMetadata -> Text -> Option scheme
mkMetadataOpts ProjectMetadata{..} projectName = mconcat totalOptions
  where
    title = Just $ fromMaybe projectName projectTitle
    maybeOptions =
      [ ("projectURL" =:) <$> projectUrl
      , ("jiraProjectKey" =:) <$> projectJiraKey
      , ("link" =:) <$> projectLink
      , ("team" =:) <$> projectTeam
      , policyOpt <$> projectPolicy
      , ("releaseGroup" =:) . releaseGroupName <$> projectReleaseGroup
      , ("releaseGroupRelease" =:) . releaseGroupRelease <$> projectReleaseGroup
      , ("title" =:) <$> title
      ]

    policyOpt (PolicyName n) = ("policy" =: n)
    policyOpt (PolicyId i) = ("policyId" =: i)

    labelOptions = map ("labels[]" =:) projectLabel
    totalOptions = catMaybes maybeOptions ++ labelOptions

mangleError :: HttpException -> FossaError
mangleError err = case errWithoutSensitiveInfo of
  JsonHttpException msg -> JsonDeserializeError msg
  VanillaHttpException he -> case he of
    HTTP.HttpExceptionRequest ereq hec -> case hec of
      HTTP.StatusCodeException res respBody -> case decodeStrict respBody of
        Just pfe -> BackendPublicFacingError (HTTP.responseStatus res) pfe
        Nothing -> StatusCodeError ereq res
      HTTP.TooManyRedirects res -> TooManyRedirectsError $ fmap (ereq,) res
      HTTP.OverlongHeaders -> OverlongHeadersError ereq
      HTTP.ResponseTimeout -> ResponseTimeoutError ereq
      HTTP.ConnectionTimeout -> ConnectionTimeoutError ereq
      HTTP.ConnectionFailure se -> ConnectionFailureError ereq se
      HTTP.InvalidStatusLine bs -> InvalidStatusLineError ereq $ show bs
      HTTP.InvalidHeader bs -> InvalidResponseHeaderError ereq $ show bs
      HTTP.InvalidRequestHeader bs -> InvalidRequestHeaderError ereq $ show bs
      HTTP.InternalException se
        | Just signIn <- fromException se -> SignInPageError signIn
        | otherwise -> InternalException se
      HTTP.ProxyConnectException host port status -> ProxyConnectError ereq (show host) port status
      HTTP.NoResponseDataReceived -> NoResponseDataError ereq
      HTTP.TlsNotSupported -> TlsNotSupportedError ereq
      HTTP.WrongRequestBodyStreamSize expected actual -> WrongRequestBodyStreamSizeError ereq expected actual
      HTTP.ResponseBodyTooShort expected actual -> ResponseBodyTooShortError ereq expected actual
      HTTP.InvalidChunkHeaders -> InvalidChunkHeadersError ereq
      HTTP.IncompleteHeaders -> IncompleteHeadersError ereq
      HTTP.InvalidDestinationHost _ -> InvalidDestinationHostError ereq
      HTTP.HttpZlibException ze -> HttpZlibError ereq $ show ze
      HTTP.InvalidProxyEnvironmentVariable var value -> InvalidProxyEnvironmentVariableError ereq var value
      HTTP.ConnectionClosed -> ConnectionClosedError ereq
      HTTP.InvalidProxySettings txt -> InvalidProxySettingsError ereq txt
    HTTP.InvalidUrlException url str -> InvalidUrlError url str
  where
    errWithoutSensitiveInfo :: HttpException
    errWithoutSensitiveInfo = redactSensitiveInfoFromException err

-- | Whether an API call failed because the connection dropped or the server was
-- busy, so the same call could work if it's made again.
isTemporaryFailure :: Result a -> Bool
isTemporaryFailure = \case
  Success _ _ -> False
  Failure _ (ErrGroup _ _ _ _ _ errs) -> any (\(ErrWithStack _ (SomeErr err)) -> maybe False isTemporary $ cast err) errs
  where
    isTemporary :: FossaError -> Bool
    isTemporary = \case
      StatusCodeError _ res -> isTemporaryStatus $ responseStatus res
      BackendPublicFacingError status _ -> isTemporaryStatus status
      ProxyConnectError _ _ _ status -> isTemporaryStatus status
      InternalException exception -> case fromException exception of
        -- The server's TLS setup is the problem, like a certificate that isn't trusted.
        Just (HandshakeFailed Error_Protocol{}) -> False
        _ -> True
      ResponseTimeoutError{} -> True
      ConnectionTimeoutError{} -> True
      ConnectionFailureError{} -> True
      ConnectionClosedError{} -> True
      NoResponseDataError{} -> True
      IncompleteHeadersError{} -> True
      InvalidChunkHeadersError{} -> True
      ResponseBodyTooShortError{} -> True
      _ -> False

    isTemporaryStatus :: HTTP.Status -> Bool
    isTemporaryStatus status = statusCode status `elem` [408, 429, 502, 503, 504, 524, 598, 599]

-- Render the request and the response.
renderRequestResponse :: HTTP.Request -> HTTP.Response a -> Doc AnsiStyle
renderRequestResponse request response = renderRequest request <> " -> " <> renderResponse response

-- Render response details for humans to read.
-- Does not render bodies.
-- TODO: Possibly render it 'viaShow' in debug mode for more info.
renderResponse :: HTTP.Response a -> Doc AnsiStyle
renderResponse = pretty . show . HTTP.statusCode . HTTP.responseStatus

-- Render request details for humans to read.
-- TODO: Possibly render it 'viaShow' in debug mode for more info.
renderRequest :: HTTP.Request -> Doc AnsiStyle
renderRequest req' =
  pretty $
    decodeUtf8 (HTTP.method req')
      <> " "
      <> renderHttpHttps
      <> decodeUtf8 (HTTP.host req')
      <> renderNonDefaultPort
      <> decodeUtf8 (HTTP.path req')
      <> decodeUtf8 (HTTP.queryString req')
  where
    renderHttpHttps :: String
    renderHttpHttps = (if HTTP.secure req' then "https" else "http") <> "://"

    renderNonDefaultPort :: String
    renderNonDefaultPort =
      if (HTTP.port req') /= defaultPort
        then ":" <> show (HTTP.port req')
        else ""

    defaultPort :: Int
    defaultPort = if HTTP.secure req' then 443 else 80

redactSensitiveInfoFromException :: HttpException -> HttpException
redactSensitiveInfoFromException (VanillaHttpException (HTTP.HttpExceptionRequest r (HTTP.StatusCodeException resp respBody))) =
  VanillaHttpException (HTTP.HttpExceptionRequest r (HTTP.StatusCodeException respWithoutCookies respBody))
  where
    respWithoutCookies :: HTTP.Response ()
    respWithoutCookies =
      resp
        { HTTP.responseHeaders = map redactCookieHeader $ HTTP.responseHeaders resp -- Don't expose `Set-Cookie`
        , HTTP.responseCookieJar = HTTP.createCookieJar [] -- Don't expose any cookies
        }

    redactCookieHeader :: HTTP.Header -> HTTP.Header
    redactCookieHeader ("Set-Cookie", _) = ("Set-Cookie", "<REDACTED>")
    redactCookieHeader h = h
redactSensitiveInfoFromException ex = ex

-----

projectEndpoint :: Url scheme -> OrgId -> Locator -> Url scheme
projectEndpoint baseurl orgid locator = baseurl /: "api" /: "cli" /: renderLocatorUrl orgid locator /: "project"

getProject ::
  APIClientEffs sig m =>
  ApiOpts ->
  ProjectRevision ->
  LocatorType ->
  m Project
getProject apiopts ProjectRevision{..} locatorType = fossaReq $ do
  (baseurl, baseopts) <- useApiOpts apiopts

  orgid <- organizationId <$> getOrganization apiopts

  let endpoint = projectEndpoint baseurl orgid $ Locator (toText locatorType) projectName Nothing

  responseBody <$> req GET endpoint NoReqBody jsonResponse baseopts

-----

getAnalyzedRevisionsEndpoint :: Url 'Https -> Url 'Https
getAnalyzedRevisionsEndpoint baseurl = baseurl /: "api" /: "cli" /: "analyzedRevisions"

-- | getAnalyzedRevisions makes a request to Core with a list of locators that we are considering scanning
--   Core will respond with a list of locators that have already been analyzed
getAnalyzedRevisions ::
  APIClientEffs sig m =>
  ApiOpts ->
  NonEmpty VendoredDependency ->
  m [Text]
getAnalyzedRevisions apiOpts vDeps = fossaReq $ do
  Organization{organizationId = orgId, orgRequiresFullFileUploads = fullFileUploads} <- getOrganization apiOpts
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  let locatorBody = GetAnalyzedRevisionsBody (NE.map (renderLocatorUrl orgId . vendoredDepToLocator) vDeps) fullFileUploads
  responseBody <$> req POST (getAnalyzedRevisionsEndpoint baseUrl) (ReqBodyJson locatorBody) jsonResponse baseOpts

-----

buildsEndpoint :: Url 'Https -> OrgId -> Locator -> Url 'Https
buildsEndpoint baseurl orgId locator = baseurl /: "api" /: "cli" /: renderLocatorUrl orgId locator /: "latest_build"

getLatestBuild ::
  APIClientEffs sig m =>
  ApiOpts ->
  ProjectRevision ->
  LocatorType ->
  m Build
getLatestBuild apiOpts ProjectRevision{..} locatorType = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts

  orgId <- organizationId <$> getOrganization apiOpts

  response <- req GET (buildsEndpoint baseUrl orgId (Locator (toText locatorType) projectName (Just projectRevision))) NoReqBody jsonResponse baseOpts
  pure (responseBody response)

----

dependencyCacheReadyEndpoint :: Url 'Https -> OrgId -> Locator -> Url 'Https
dependencyCacheReadyEndpoint baseurl orgId locator = baseurl /: "api" /: "cli" /: renderLocatorUrl orgId locator /: "dependencies-cache" /: "status"

getRevisionDependencyCacheStatus ::
  APIClientEffs sig m =>
  ApiOpts ->
  ProjectRevision ->
  LocatorType ->
  m RevisionDependencyCache
getRevisionDependencyCacheStatus apiOpts ProjectRevision{..} locatorType = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  orgId <- organizationId <$> getOrganization apiOpts
  response <- req GET (dependencyCacheReadyEndpoint baseUrl orgId (Locator (toText locatorType) projectName (Just projectRevision))) NoReqBody jsonResponse baseOpts
  pure (responseBody response)

---------- Archive and SBOM build queueing. This Endpoint ensures that after an archive or SBOM is uploaded, it is scanned.

archiveBuildURL :: Url 'Https -> Url 'Https
archiveBuildURL baseUrl = baseUrl /: "api" /: "components" /: "build"

-- options for archiveBuildUpload and sbomBuildUpload
data BuildOptions = BuildOptions
  { isDependency :: Bool
  , fileType :: ComponentUploadFileType
  , rebuild :: DependencyRebuild
  , isRawLicenseScan :: Bool
  , team :: Maybe Text
  }

archiveBuildUpload ::
  APIClientEffs sig m =>
  ApiOpts ->
  [Archive] ->
  DependencyRebuild ->
  m ()
archiveBuildUpload apiOpts archives rebuild = context "request build for archives" . context ("rebuild: " <> toText rebuild) $ do
  -- The API route expects an array of archives, but doesn't properly handle multiple archives.
  -- Given that, each archive's build is requested one by one.
  let options = BuildOptions True ArchiveUpload rebuild True Nothing
  traverse_ (archiveBuildUpload' apiOpts options) archives

sbomBuildUpload ::
  APIClientEffs sig m =>
  ApiOpts ->
  Archive ->
  Maybe Text ->
  DependencyRebuild ->
  m ()
sbomBuildUpload apiOpts archive team rebuild = context "request build for sbom" . context ("rebuild: " <> toText rebuild) $ do
  -- The API route expects an array of archives, but doesn't properly handle multiple archives.
  -- So just pass in the single archive to archiveBuildUpload'
  let options = BuildOptions False SBOMUpload rebuild False team
  void $ archiveBuildUpload' apiOpts options archive

archiveBuildUpload' ::
  APIClientEffs sig m =>
  ApiOpts ->
  BuildOptions ->
  Archive ->
  m (Maybe ())
archiveBuildUpload' apiOpts options archive = context ("archive: '" <> toText archive) . runEmpty . fossaReqAllow401 $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts

  let someOpts = "dependency" =: (isDependency options) <> "rawLicenseScan" =: (isRawLicenseScan options) <> "fileType" =: uploadFileTypeToFetcherName (fileType options)
  let opts = case (team options) of
        Nothing -> someOpts
        Just t -> someOpts <> "team" =: t
  let archiveProjects = ArchiveComponents [archive] (rebuild options) FileUploadFullContent

  -- The response appears to either be "Created" for new builds, or an error message for existing builds.
  -- Making the actual return value of "Created" essentially worthless.
  _ <- context "queue build" $ req POST (archiveBuildURL baseUrl) (ReqBodyJson archiveProjects) bsResponse (baseOpts <> opts)
  pure ()

---------- license-scan build queueing. This Endpoint ensures that after a license-scan is uploaded, it is scanned.

licenseScanFinalizeUrl :: Url 'Https -> Url 'Https
licenseScanFinalizeUrl baseUrl = baseUrl /: "api" /: "license_scan" /: "finalize"

licenseScanFinalize ::
  APIClientEffs sig m =>
  ApiOpts ->
  ArchiveComponents ->
  m ()
licenseScanFinalize apiOpts archiveProjects = do
  -- The latency for scans with hundreds of license scans is way too high, leading to spurious error messages.
  -- https://fossa.atlassian.net/browse/ANE-2272
  traverse_ (licenseScanFinalize' apiOpts) $ chunkArchiveComponents 100 archiveProjects

licenseScanFinalize' ::
  APIClientEffs sig m =>
  ApiOpts ->
  ArchiveComponents ->
  m (Maybe ())
licenseScanFinalize' apiOpts archiveProjects = runEmpty $
  fossaReqAllow401 $ do
    (baseUrl, baseOpts) <- useApiOpts apiOpts

    let opts = "dependency" =: True <> "rawLicenseScan" =: True

    _ <-
      context "Queuing a build for all license scan uploads" $
        req POST (licenseScanFinalizeUrl baseUrl) (ReqBodyJson archiveProjects) ignoreResponse (baseOpts <> opts)
    pure ()

---------- The signed URL endpoint returns a URL endpoint that can be used to directly upload to an S3 bucket.

signedURLEndpoint :: Url 'Https -> Url 'Https
signedURLEndpoint baseUrl = baseUrl /: "api" /: "components" /: "signed_url"

getSignedURL ::
  APIClientEffs sig m =>
  ApiOpts ->
  ComponentUploadFileType ->
  Text ->
  Text ->
  m SignedURL
getSignedURL apiOpts fileType revision packageName = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts

  let opts = "packageSpec" =: packageName <> "revision" =: revision <> "fileType" =: uploadFileTypeToFetcherName fileType

  response <-
    context ("Retrieving a signed S3 URL for " <> packageName) $
      req GET (signedURLEndpoint baseUrl) NoReqBody jsonResponse (baseOpts <> opts)
  pure (responseBody response)

---------- The signed First-Party Scan URL endpoint returns a URL endpoint that can be used to directly upload the results of a first-party scan to an S3 bucket.

signedFirstPartyScanURLEndpoint :: Url 'Https -> Url 'Https
signedFirstPartyScanURLEndpoint baseUrl = baseUrl /: "api" /: "first_party_scan" /: "signed_url"

getSignedFirstPartyScanURL ::
  APIClientEffs sig m =>
  ApiOpts ->
  Text ->
  Text ->
  m SignedURL
getSignedFirstPartyScanURL apiOpts revision packageName = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts

  let opts = "packageSpec" =: packageName <> "revision" =: revision

  response <-
    context ("Retrieving a signed S3 URL for license scan results of " <> packageName) $
      req GET (signedFirstPartyScanURLEndpoint baseUrl) NoReqBody jsonResponse (baseOpts <> opts)
  pure (responseBody response)

---------- The signed License Scan URL endpoint returns a URL endpoint that can be used to directly upload the results of a license scan to an S3 bucket.

signedLicenseScanURLEndpoint :: Url 'Https -> Url 'Https
signedLicenseScanURLEndpoint baseUrl = baseUrl /: "api" /: "license_scan" /: "signed_url"

getSignedLicenseScanURL ::
  APIClientEffs sig m =>
  ApiOpts ->
  Text ->
  Text ->
  m SignedURL
getSignedLicenseScanURL apiOpts revision packageName = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts

  let opts = "packageSpec" =: packageName <> "revision" =: revision

  response <-
    context ("Retrieving a signed S3 URL for license scan results of " <> packageName) $
      req GET (signedLicenseScanURLEndpoint baseUrl) NoReqBody jsonResponse (baseOpts <> opts)
  pure (responseBody response)

---------- The archive upload function uploads the file it is given directly to the signed URL it is provided.

archiveUpload ::
  APIClientEffs sig m =>
  SignedURL ->
  FilePath ->
  m ByteString
archiveUpload signedArcURI arcFile = fossaReq $ do
  let arcURL = URI.mkURI $ signedURL signedArcURI

  uri <- fromMaybeText ("Invalid URL: " <> signedURL signedArcURI) arcURL
  validatedURI <- fromMaybeText ("Invalid URI: " <> toText (show uri)) (useURI uri)

  response <- context ("Uploading project archive to " <> signedURL signedArcURI) $ case validatedURI of
    Left (url, options) -> uploadArchiveRequest url options
    Right (url, options) -> uploadArchiveRequest url options
  pure (responseBody response)
  where
    uploadArchiveRequest url options = reqCb PUT url (ReqBodyFile arcFile) lbsResponse options (pure . requestEncoder)

---------- The license scan result upload function uploads the JSON license result directly to the signed URL it is provided.

licenseScanResultUpload ::
  APIClientEffs sig m =>
  SignedURL ->
  LicenseSourceUnit ->
  m LbsResponse
licenseScanResultUpload signedUploadURI licenseScanResult = fossaReq $ do
  let uploadURL = URI.mkURI $ signedURL signedUploadURI

  uri <- fromMaybeText ("Invalid URL: " <> signedURL signedUploadURI) uploadURL
  validatedURI <- fromMaybeText ("Invalid URI: " <> toText (show uri)) (useURI uri)

  zipped <- sendIO $ evaluate zippedLicenseResult

  context ("Uploading license scan result to " <> signedURL signedUploadURI) $ case validatedURI of
    Left (httpUrl, httpOptions) -> uploadArchiveRequest zipped httpUrl httpOptions
    Right (httpsUrl, httpsOptions) -> uploadArchiveRequest zipped httpsUrl httpsOptions
  where
    zippedLicenseResult :: BS.ByteString
    zippedLicenseResult = toStrict $ GZIP.compress $ encode licenseScanResult
    -- We send gzipped json, so we can't use req's JSON utilities.
    uploadArchiveRequest :: (MonadHttp m) => BS.ByteString -> Url scheme -> Option scheme -> m LbsResponse
    uploadArchiveRequest body url options = reqCb PUT url (ReqBodyBs body) lbsResponse options (pure . requestEncoder)

---------- The first-party scan result upload function uploads the JSON license result directly to the signed URL it is provided.

firstPartyScanResultUpload ::
  APIClientEffs sig m =>
  SignedURL ->
  NE.NonEmpty FullSourceUnit ->
  m LbsResponse
firstPartyScanResultUpload signedUploadURI firstPartyScanResult = fossaReq $ do
  let uploadURL = URI.mkURI $ signedURL signedUploadURI

  uri <- fromMaybeText ("Invalid URL: " <> signedURL signedUploadURI) uploadURL
  validatedURI <- fromMaybeText ("Invalid URI: " <> toText (show uri)) (useURI uri)

  zipped <- sendIO $ evaluate zippedLicenseResult

  context ("Uploading first-party scan result to " <> signedURL signedUploadURI) $ case validatedURI of
    Left (httpUrl, httpOptions) -> uploadArchiveRequest zipped httpUrl httpOptions
    Right (httpsUrl, httpsOptions) -> uploadArchiveRequest zipped httpsUrl httpsOptions
  where
    zippedLicenseResult :: BS.ByteString
    zippedLicenseResult = toStrict $ GZIP.compress $ encode firstPartyScanResult
    -- We send gzipped json, so we can't use req's JSON utilities.
    uploadArchiveRequest :: (MonadHttp m) => BS.ByteString -> Url scheme -> Option scheme -> m LbsResponse
    uploadArchiveRequest body url options = reqCb PUT url (ReqBodyBs body) lbsResponse options (pure . requestEncoder)

-- requestEncoder properly encodes the Request path.
-- The default encoding logic does not encode "+" ot "$" characters which makes AWS very angry.
-- This is accomplished by passing "True" to "Http.urlEncode" to signify that we want to encode more characters.
requestEncoder :: C.Request -> C.Request
requestEncoder r = r{C.path = encoder (C.path r)}

encoder :: BS.ByteString -> BS.ByteString
encoder path = BS.singleton slashWord8 <> joined
  where
    split :: [BS.ByteString]
    split = BS.split slashWord8 path
    filtered :: [BS.ByteString]
    filtered = filter (/= BS.empty) split
    encoded :: [BS.ByteString]
    encoded = map (HTTP.urlEncode True) filtered
    joined :: BS.ByteString
    joined = BS.intercalate (BS.singleton slashWord8) encoded

slashWord8 :: Word8
slashWord8 = fromIntegral $ fromEnum '/'

----------

issuesEndpoint :: Url 'Https -> OrgId -> Locator -> Url 'Https
issuesEndpoint baseUrl orgId locator = baseUrl /: "api" /: "cli" /: renderLocatorUrl orgId locator /: "issues"

getIssues ::
  APIClientEffs sig m =>
  ApiOpts ->
  ProjectRevision ->
  Maybe DiffRevision ->
  LocatorType ->
  m Issues
getIssues apiOpts ProjectRevision{..} diffRevision locatorType = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  org <- getOrganization apiOpts

  opts <- case (diffRevision, orgSupportsIssueDiffs org) of
    (Just (DiffRevision diffRev), True) -> pure (baseOpts <> "diffRevision" =: diffRev)
    (Just _, False) -> fatal $ EndpointDoesNotSupportIssueDiffing getSourceLocation
    (Nothing, _) -> pure baseOpts

  response <-
    req
      GET
      (issuesEndpoint baseUrl (organizationId org) (Locator (toText locatorType) projectName (Just projectRevision)))
      NoReqBody
      jsonResponse
      opts

  pure (responseBody response)

newtype EndpointDoesNotSupportIssueDiffing = EndpointDoesNotSupportIssueDiffing SourceLocation

instance ToDiagnostic EndpointDoesNotSupportIssueDiffing where
  renderDiagnostic :: EndpointDoesNotSupportIssueDiffing -> Errata
  renderDiagnostic (EndpointDoesNotSupportIssueDiffing srcLoc) =
    errataSimple (Just "Provided endpoint does not support issue diffing") (createEmptyBlock srcLoc) (Just "If this instance of FOSSA is on-premise, it likely needs to be updated")

---------------

attributionEndpoint :: Url 'Https -> OrgId -> Locator -> ReportOutputFormat -> Url 'Https
attributionEndpoint baseurl orgId locator format = appendSegment format $ baseurl /: "api" /: "revisions" /: renderLocatorUrl orgId locator /: "attribution"
  where
    appendSegment :: ReportOutputFormat -> Url a -> Url a
    appendSegment fmt input =
      case fmt of
        ReportJson -> input /: "json"
        ReportMarkdown -> input /: "full" /: "MD"
        ReportSpdx -> input /: "full" /: "spdx"
        ReportSpdxJSON -> input /: "full" /: "SPDX_JSON"
        ReportSpdx3JSON -> input /: "full" /: "SPDX3_JSON"
        ReportCycloneDXJSON -> input /: "full" /: "CYCLONEDX_JSON"
        ReportCycloneDXXML -> input /: "full" /: "CYCLONEDX_XML"
        ReportPlainText -> input /: "full" /: "TXT"
        ReportHTML -> input /: "full" /: "HTML"
        ReportCSV -> input /: "full" /: "CSV"

getAttributionJson ::
  APIClientEffs sig m =>
  ApiOpts ->
  ProjectRevision ->
  LocatorType ->
  m Attr.Attribution
getAttributionJson apiOpts ProjectRevision{..} locatorType = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  let packageDownloadUrl :: String
      packageDownloadUrl = "PackageDownloadUrl"
      opts =
        baseOpts
          <> "includeDeepDependencies"
            =: True
          <> "includeHashAndVersionData"
            =: True
          <> "dependencyInfoOptions[]"
            =: packageDownloadUrl
          <> "includeCopyrightList"
            =: True
          -- Large reports can take over a minute to generate, so increase the timeout to 10 minutes
          <> responseTimeoutSeconds 600
  orgId <- organizationId <$> getOrganization apiOpts
  response <- req GET (attributionEndpoint baseUrl orgId (Locator (locatorAPIText locatorType) projectName (Just projectRevision)) ReportJson) NoReqBody jsonResponse opts
  pure (responseBody response)

getAttribution ::
  APIClientEffs sig m =>
  ApiOpts ->
  ProjectRevision ->
  ReportOutputFormat ->
  LocatorType ->
  m Text
getAttribution apiOpts revision ReportJson locatorType = fossaReq $ do
  jsonValue <- getAttributionJson apiOpts revision locatorType
  pure . decodeUtf8 $ Aeson.encode jsonValue
getAttribution apiOpts ProjectRevision{..} format locatorType = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  -- Large reports can take over a minute to generate, so increase the timeout to 10 minutes
  let opts = baseOpts <> responseTimeoutSeconds 600

  orgId <- organizationId <$> getOrganization apiOpts
  response <- req GET (attributionEndpoint baseUrl orgId (Locator (locatorAPIText locatorType) projectName (Just projectRevision)) format) NoReqBody bsResponse opts
  pure (decodeUtf8 $ responseBody response)

----------

organizationEndpoint :: Url scheme -> Url scheme
organizationEndpoint baseurl = baseurl /: "api" /: "cli" /: "organization"

getOrganization :: APIClientEffs sig m => ApiOpts -> m Organization
getOrganization apiOpts = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  responseBody <$> req GET (organizationEndpoint baseUrl) NoReqBody jsonResponse baseOpts

----------

tokenTypeEndpoint :: Url scheme -> Url scheme
tokenTypeEndpoint baseurl = baseurl /: "api" /: "cli" /: "token_type"

getTokenType :: APIClientEffs sig m => ApiOpts -> m TokenTypeResponse
getTokenType apiOpts = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  responseBody <$> req GET (tokenTypeEndpoint baseUrl) NoReqBody jsonResponse baseOpts

contributorsEndpoint :: Url scheme -> Url scheme
contributorsEndpoint baseurl = baseurl /: "api" /: "contributors"

uploadContributors :: APIClientEffs sig m => ApiOpts -> Text -> Contributors -> m ()
uploadContributors apiOpts locator contributors = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts

  let opts = baseOpts <> "locator" =: locator

  _ <- req POST (contributorsEndpoint baseUrl) (ReqBodyJson contributors) ignoreResponse opts
  pure ()

----------

-- | Core expects an object for each fingerprint.
-- This type allows us to convert a fingerprint to the required object.
newtype FingerprintAssertion = FingerprintAssertion
  { fingerprintRaw :: Fingerprint Raw
  }

instance ToJSON FingerprintAssertion where
  toJSON FingerprintAssertion{..} =
    object
      [ "fingerprint_sha_256" .= fingerprintRaw
      ]

-- | The set of necessary data to describe a user defined binary assertion to the FOSSA API.
data UserDefinedAssertionBody = UserDefinedAssertionBody
  { bodyName :: Text
  , bodyVersion :: Text
  , bodyLicense :: Text
  , bodyDescription :: Maybe Text
  , bodyUrl :: Maybe Text
  , bodyFingerprints :: [FingerprintAssertion]
  }

instance ToJSON UserDefinedAssertionBody where
  toJSON UserDefinedAssertionBody{..} =
    object
      [ "name" .= bodyName
      , "version" .= bodyVersion
      , "license" .= bodyLicense
      , "description" .= bodyDescription
      , "url" .= bodyUrl
      , "fingerprints" .= bodyFingerprints
      ]

assertUserDefinedBinariesEndpoint :: Url scheme -> Url scheme
assertUserDefinedBinariesEndpoint baseurl = baseurl /: "api" /: "iat" /: "binary"

assertUserDefinedBinaries :: APIClientEffs sig m => ApiOpts -> IAT.UserDefinedAssertionMeta -> [Fingerprint Raw] -> m ()
assertUserDefinedBinaries apiOpts IAT.UserDefinedAssertionMeta{..} fingerprints = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  let body = UserDefinedAssertionBody assertedName assertedVersion assertedLicense assertedDescription assertedUrl (FingerprintAssertion <$> fingerprints)
  _ <- req POST (assertUserDefinedBinariesEndpoint baseUrl) (ReqBodyJson body) ignoreResponse baseOpts
  pure ()

assertRevisionBinariesEndpoint :: Url scheme -> Locator -> Url scheme
assertRevisionBinariesEndpoint baseurl locator = baseurl /: "api" /: "iat" /: "binary" /: renderLocator locator

assertRevisionBinaries :: APIClientEffs sig m => ApiOpts -> Locator -> [Fingerprint Raw] -> m ()
assertRevisionBinaries apiOpts locator fingerprints = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  let body = FingerprintAssertion <$> fingerprints
  _ <- req POST (assertRevisionBinariesEndpoint baseUrl locator) (ReqBodyJson body) ignoreResponse baseOpts
  pure ()

resolveUserDefinedBinaryEndpoint :: Url scheme -> IAT.UserDep -> Url scheme
resolveUserDefinedBinaryEndpoint baseurl dep = baseurl /: "api" /: "iat" /: "resolve" /: "user-defined" /: IAT.renderUserDep dep

resolveUserDefinedBinary :: APIClientEffs sig m => ApiOpts -> IAT.UserDep -> m IAT.UserDefinedAssertionMeta
resolveUserDefinedBinary apiOpts dep = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  responseBody <$> req GET (resolveUserDefinedBinaryEndpoint baseUrl dep) NoReqBody jsonResponse baseOpts

-- | The revision dependencies endpoint contains a lot of information we don't need. This intermediate type allows us to throw it away.
newtype ResolvedDependency = ResolvedDependency {unwrapResolvedDependency :: VSI.Locator}

instance FromJSON ResolvedDependency where
  parseJSON = withObject "ResolvedProjectDependencies" $ \obj -> do
    ResolvedDependency <$> obj .: "loc"

resolveProjectDependenciesEndpoint :: Url scheme -> VSI.Locator -> Url scheme
resolveProjectDependenciesEndpoint baseurl locator = baseurl /: "api" /: "revisions" /: VSI.renderLocator locator /: "dependencies"

resolveProjectDependencies :: APIClientEffs sig m => ApiOpts -> VSI.Locator -> m [VSI.Locator]
resolveProjectDependencies apiOpts locator = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts

  let opts = baseOpts <> "include_ignored" =: False
  (dependencies :: [ResolvedDependency]) <- responseBody <$> req GET (resolveProjectDependenciesEndpoint baseUrl locator) NoReqBody jsonResponse opts

  pure $ map unwrapResolvedDependency dependencies

----------

baseVsiUrl :: Url scheme -> Url scheme
baseVsiUrl baseurl = baseurl /: "api" /: "proxy" /: "sherlock"

-- | This body option allows us to use a JSON object as the request body.
-- Just wrap a data type that is an instance of 'ToJSON' type class and you are done:
-- it will be converted to JSON and inserted as request body.
--
-- This type is a replacement for @HTTP.ReqBodyJson@, because some services aren't tolerant
-- of the charset declaration appended to 'Content-Type' by that body provider.
-- Specifically, the VSI backend wants explicitly only an 'application/json' value.
--
-- This body option sets the @Content-Type@ header to @\"application/json\"@ value.
newtype ReqBodyJsonCompat a = ReqBodyJsonCompat a

instance ToJSON a => HttpBody (ReqBodyJsonCompat a) where
  getRequestBody (ReqBodyJsonCompat a) = HTTP.RequestBodyLBS (encode a)
  getRequestContentType _ = pure "application/json"

data VSICreateScanRequestBody = VSICreateScanRequestBody
  { vsiCreateScanRequestBodyOrgID :: OrgId
  , vsiCreateScanRequestBodyProjectID :: Text
  , vsiCreateScanRequestBodyRevisionID :: Text
  }

instance ToJSON VSICreateScanRequestBody where
  toJSON VSICreateScanRequestBody{..} =
    object
      [ "OrganizationID" .= vsiCreateScanRequestBodyOrgID
      , "ProjectID" .= vsiCreateScanRequestBodyProjectID
      , "RevisionID" .= vsiCreateScanRequestBodyRevisionID
      ]

newtype VSICreateScanResponseBody = VSICreateScanResponseBody {unVSICreateScanResponseBody :: VSI.ScanID}

instance FromJSON VSICreateScanResponseBody where
  parseJSON = withObject "VSICreateScanResponseBody" $ \obj -> VSICreateScanResponseBody <$> obj .: "ScanID"

vsiCreateScanEndpoint :: Url scheme -> Url scheme
vsiCreateScanEndpoint baseurl = baseVsiUrl baseurl /: "scans"

vsiCreateScan :: APIClientEffs sig m => ApiOpts -> ProjectRevision -> m VSI.ScanID
vsiCreateScan apiOpts ProjectRevision{..} = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts

  orgId <- organizationId <$> getOrganization apiOpts
  let projectID = renderLocator $ Locator "custom" projectName Nothing
  let reqBody = VSICreateScanRequestBody orgId projectRevision projectID

  body <- responseBody <$> req POST (vsiCreateScanEndpoint baseUrl) (ReqBodyJsonCompat reqBody) jsonResponse baseOpts
  pure $ unVSICreateScanResponseBody body

newtype VSIAddFilesToScanRequestBody = VSIAddFilesToScanRequestBody {vsiAddFilesToScanRequestBodyFiles :: Map FilePath Fingerprint.Combined}

instance ToJSON VSIAddFilesToScanRequestBody where
  toJSON VSIAddFilesToScanRequestBody{..} = object ["ScanData" .= vsiAddFilesToScanRequestBodyFiles]

vsiAddFilesToScanEndpoint :: Url scheme -> VSI.ScanID -> Url scheme
vsiAddFilesToScanEndpoint baseurl (VSI.ScanID scanID) = baseVsiUrl baseurl /: "scans" /: scanID /: "files"

vsiAddFilesToScan :: APIClientEffs sig m => ApiOpts -> VSI.ScanID -> Map (Path Rel File) Fingerprint.Combined -> m ()
vsiAddFilesToScan apiOpts scanID files = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts

  -- This is in the API layer because it's an implementation detail of the API.
  -- The API expects all file paths to be normalized to forward slashes.
  let normalized = Map.fromList . normalizeFiles $ Map.toList files
  let body = VSIAddFilesToScanRequestBody normalized
  _ <- req POST (vsiAddFilesToScanEndpoint baseUrl scanID) (ReqBodyJsonCompat body) ignoreResponse baseOpts

  pure ()
  where
    normalizeFiles :: [(Path Rel File, Fingerprint.Combined)] -> [(FilePath, Fingerprint.Combined)]
    normalizeFiles = map normalizeFile

    normalizeFile :: (Path Rel File, Fingerprint.Combined) -> (FilePath, Fingerprint.Combined)
    normalizeFile (path, fp) = (normalizePath path, fp)

    normalizePath :: Path Rel File -> FilePath
    normalizePath input | pathSeparator == '/' = toFilePath input
    normalizePath input = toString . Text.intercalate "/" $ toText <$> splitDirectories (toFilePath input)

-- | The 'vsiCompleteScanFilePath' is an absolute path denoting what portion of the scan should be considered complete.
-- In this path structure, '/' means "the root of the scan".
-- Technically this should really be a @Path Abs Dir@, because that's what it represents in the backend.
-- However @$(mkAbsDir "/")@ fails in Windows builds, and is the only thing we ever actually pass in, so leaving it @Text@.
newtype VSICompleteScanRequestBody = VSICompleteScanRequestBody {vsiCompleteScanFilePath :: Text}

instance ToJSON VSICompleteScanRequestBody where
  toJSON VSICompleteScanRequestBody{..} = object ["FilePath" .= toText vsiCompleteScanFilePath]

vsiCompleteScanEndpoint :: Url scheme -> VSI.ScanID -> Url scheme
vsiCompleteScanEndpoint baseurl (VSI.ScanID scanID) = baseVsiUrl baseurl /: "scans" /: scanID /: "complete"

vsiCompleteScan :: APIClientEffs sig m => ApiOpts -> VSI.ScanID -> m ()
vsiCompleteScan apiOpts scanID = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts

  -- Completing the scan can take a fair amount of time for very large scans.
  -- For a project the size of Chromium, for example, it could take a minute or two (the server does a lot of work to mark a scan complete today).
  -- This timeout value wasn't chosen for any specific reason other than "it's unlikely we'll ever hit this for projects of the size we envision people scanning".
  let opts = baseOpts <> responseTimeoutSeconds 600

  -- Indicate that the entire scan is complete.
  let body = VSICompleteScanRequestBody "/"
  _ <- req PUT (vsiCompleteScanEndpoint baseUrl scanID) (ReqBodyJsonCompat body) ignoreResponse opts
  pure ()

newtype VSIScanAnalysisStatusBody = VSIScanAnalysisStatusBody {unVSIScanAnalysisStatusBody :: VSI.AnalysisStatus}

instance FromJSON VSIScanAnalysisStatusBody where
  parseJSON = withObject "VSIScanAnalysisStatusBody" $ \obj -> do
    status <- obj .: "Status"
    pure . VSIScanAnalysisStatusBody $ VSI.parseAnalysisStatus status

vsiScanAnalysisStatusEndpoint :: Url scheme -> VSI.ScanID -> Url scheme
vsiScanAnalysisStatusEndpoint baseurl (VSI.ScanID scanID) = baseVsiUrl baseurl /: "scans" /: scanID /: "status" /: "analysis"

vsiScanAnalysisStatus :: APIClientEffs sig m => ApiOpts -> VSI.ScanID -> m VSI.AnalysisStatus
vsiScanAnalysisStatus apiOpts scanID = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  body <- responseBody <$> req GET (vsiScanAnalysisStatusEndpoint baseUrl scanID) NoReqBody jsonResponse baseOpts
  pure $ unVSIScanAnalysisStatusBody body

vsiDownloadInferencesEndpoint :: Url scheme -> VSI.ScanID -> Url scheme
vsiDownloadInferencesEndpoint baseurl (VSI.ScanID scanID) = baseVsiUrl baseurl /: "scans" /: scanID /: "inferences"

vsiDownloadInferences :: APIClientEffs sig m => ApiOpts -> VSI.ScanID -> m VSI.VsiExportedInferencesBody
vsiDownloadInferences apiOpts scanID = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  responseBody <$> req GET (vsiDownloadInferencesEndpoint baseUrl scanID) NoReqBody jsonResponse baseOpts

endpointAppManifest :: Url scheme -> Url scheme
endpointAppManifest baseurl = baseurl /: "rest" /: "applinks" /: "*" /: "manifest"

newtype AppManifest = AppManifest {endpointAppVersion :: Text} deriving (Show, Eq, Ord)

instance FromXML AppManifest where
  parseElement el = AppManifest <$> child "version" el

getEndpointVersion :: APIClientEffs sig m => ApiOpts -> m Text
getEndpointVersion apiOpts = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  body <- responseBody <$> req GET (endpointAppManifest baseUrl) NoReqBody bsResponse baseOpts
  case parseXML (decodeUtf8 body) of
    Left err -> fatalText (xmlErrorPretty err)
    Right (appManifest :: AppManifest) -> pure $ endpointAppVersion appManifest

---- Analysis workflow

-- | The analysis service sits behind the same ingress path prefix as
-- 'containerUploadUrl' for 'Sparkle': a plain path route, so the request and
-- its bearer token arrive unchanged and the service resolves the org from the
-- token.
analysisWorkflowsEndpoint :: Url 'Https -> Url 'Https
analysisWorkflowsEndpoint baseUrl = baseUrl /: "api" /: "proxy" /: "analysis" /: "api" /: "v1" /: "analysis-workflows"

uploadAnalysisWorkflow ::
  APIClientEffs sig m =>
  ApiOpts ->
  Locator ->
  Aeson.Value ->
  m AnalysisWorkflowId
uploadAnalysisWorkflow apiOpts locator workflowData = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  let envelope = AnalysisWorkflowUpload locator workflowData
  response <-
    context ("Uploading the workflow result for " <> renderLocator locator) $
      req POST (analysisWorkflowsEndpoint baseUrl) (ReqBodyJson envelope) jsonResponse baseOpts
  pure (responseBody response)

---- Path Dependency

signedLicenseScanPathDependencyURLEndpoint :: Url 'Https -> Url 'Https
signedLicenseScanPathDependencyURLEndpoint baseUrl = baseUrl /: "api" /: "cli" /: "path_dependency_scan" /: "upload"

getUploadURLForPathDependency ::
  APIClientEffs sig m =>
  ApiOpts ->
  Text ->
  Text ->
  ProjectRevision ->
  FileUpload ->
  m PathDependencyUpload
getUploadURLForPathDependency apiOpts path version ProjectRevision{..} upload = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  let projectLocator = Locator "custom" projectName (Just projectRevision)
  let req' = PathDependencyUploadReq path version projectLocator upload
  response <-
    context ("Retrieving a signed S3 URL for license scan results of " <> path) $
      req POST (signedLicenseScanPathDependencyURLEndpoint baseUrl) (ReqBodyJson req') jsonResponse baseOpts
  pure (responseBody response)

pathDependencyFinalizeUrl :: Url 'Https -> Url 'Https
pathDependencyFinalizeUrl baseUrl = baseUrl /: "api" /: "cli" /: "path_dependency_scan" /: "finalize"

finalizePathDependencyScan ::
  APIClientEffs sig m =>
  ApiOpts ->
  [Locator] ->
  Bool ->
  m (Maybe ())
finalizePathDependencyScan apiOpts locators forceRebuild = runEmpty $
  fossaReqAllow401 $ do
    -- The latency for scans with hundreds of license scans is way too high, leading to spurious error messages.
    -- Reference: https://fossa.atlassian.net/browse/ANE-2272
    --
    -- No similar issue was reported for this method,
    -- but since it uses the same methodology I decided it was better to go ahead and do it.
    (baseUrl, baseOpts) <- useApiOpts apiOpts
    traverse_ (finalize baseUrl baseOpts) $ chunk 100 locators
  where
    mkReq locs = PathDependencyFinalizeReq locs forceRebuild
    finalize baseUrl baseOpts locs =
      context "Queuing a build for all license scan uploads" $
        req POST (pathDependencyFinalizeUrl baseUrl) (ReqBodyJson (mkReq locs)) ignoreResponse (baseOpts)

alreadyAnalyzedPathRevisionURLEndpoint :: Url 'Https -> Locator -> Url 'Https
alreadyAnalyzedPathRevisionURLEndpoint baseUrl locator = baseUrl /: "api" /: "cli" /: "path_dependency_scan" /: renderLocator locator /: "analyzed"

alreadyAnalyzedPathRevision ::
  APIClientEffs sig m =>
  ApiOpts ->
  ProjectRevision ->
  m (AnalyzedPathDependenciesResp)
alreadyAnalyzedPathRevision apiOpts ProjectRevision{..} = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  let projectLocator = Locator "custom" projectName (Just projectRevision)
  let url = alreadyAnalyzedPathRevisionURLEndpoint baseUrl projectLocator
  response <-
    context ("Retrieving already analyzed path dependencies") $
      req GET url NoReqBody jsonResponse baseOpts
  pure (responseBody response)

-- Reachability --

signedReachabilityContentURLEndpoint :: Url 'Https -> Url 'Https
signedReachabilityContentURLEndpoint baseUrl = baseUrl /: "api" /: "cli" /: "reachability" /: "content" /: "upload"

signedReachabilityBuildURLEndpoint :: Url 'Https -> Url 'Https
signedReachabilityBuildURLEndpoint baseUrl = baseUrl /: "api" /: "cli" /: "reachability" /: "build" /: "upload"

getReachabilityContentSignedUrl ::
  APIClientEffs sig m =>
  ApiOpts ->
  Map Text Text ->
  m SignedURLWithKey
getReachabilityContentSignedUrl apiOpts metadata = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  response <-
    context ("Retrieving a signed S3 URL for reachability content upload") $
      req POST (signedReachabilityContentURLEndpoint baseUrl) (ReqBodyJson metadata) jsonResponse baseOpts
  pure (responseBody response)

getReachabilityBuildSignedUrl ::
  APIClientEffs sig m =>
  ApiOpts ->
  ProjectRevision ->
  ProjectMetadata ->
  m SignedURL
getReachabilityBuildSignedUrl apiOpts ProjectRevision{..} metadata = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  let opts =
        "locator"
          =: renderLocator (Locator "custom" projectName (Just projectRevision))
          <> mkMetadataOpts metadata projectName
  response <-
    context ("Retrieving a signed S3 URL for reachability build upload") $
      req POST (signedReachabilityBuildURLEndpoint baseUrl) NoReqBody jsonResponse (baseOpts <> opts)
  pure (responseBody response)

uploadReachabilityBuild ::
  (APIClientEffs sig m, ToJSON a) =>
  SignedURL ->
  a ->
  m LbsResponse
uploadReachabilityBuild signedUrl content = fossaReq $ do
  let uploadURL = URI.mkURI $ signedURL signedUrl

  uri <- fromMaybeText ("Invalid URL: " <> signedURL signedUrl) uploadURL
  validatedURI <- fromMaybeText ("Invalid URI: " <> toText (show uri)) (useURI uri)

  context ("Uploading reachability build result to " <> signedURL signedUrl) $ case validatedURI of
    Left (httpUrl, httpOptions) -> uploadReq httpUrl httpOptions
    Right (httpsUrl, httpsOptions) -> uploadReq httpsUrl httpsOptions
  where
    encoded :: BS.ByteString
    encoded = toStrict $ encode content

    uploadReq :: (MonadHttp m) => Url scheme -> Option scheme -> m LbsResponse
    uploadReq url options = reqCb PUT url (ReqBodyBs encoded) lbsResponse options (pure . requestEncoder)

uploadReachabilityContent ::
  APIClientEffs sig m =>
  SignedURLWithKey ->
  ByteString ->
  m (Text)
uploadReachabilityContent signedUrl bs = fossaReq $ do
  let uploadURL = URI.mkURI $ surlwkSignedURL signedUrl

  uri <- fromMaybeText ("Invalid URL: " <> surlwkSignedURL signedUrl) uploadURL
  validatedURI <- fromMaybeText ("Invalid URI: " <> toText (show uri)) (useURI uri)

  void $ context ("Uploading reachability parsed content to " <> surlwkSignedURL signedUrl) $ case validatedURI of
    Left (httpUrl, httpOptions) -> uploadReq httpUrl httpOptions
    Right (httpsUrl, httpsOptions) -> uploadReq httpsUrl httpsOptions

  pure $ surlwkKey signedUrl
  where
    uploadReq :: (MonadHttp m) => Url scheme -> Option scheme -> m LbsResponse
    uploadReq url options =
      reqCb
        PUT
        url
        (Req.ReqBodyLbs bs)
        lbsResponse
        options
        (pure . requestEncoder)

policiesURLEndpoint :: Url 'Https -> Url 'Https
policiesURLEndpoint baseUrl = baseUrl /: "api" /: "policies"

getPolicies ::
  APIClientEffs sig m =>
  ApiOpts ->
  m [CoreTypes.Policy]
getPolicies apiOpts = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  resp <-
    context "Retrieving policies" $
      req GET (policiesURLEndpoint baseUrl) NoReqBody jsonResponse baseOpts
  pure (responseBody resp)

teamsURLEndpoint :: Url 'Https -> Url 'Https
teamsURLEndpoint baseUrl = baseUrl /: "api" /: "teams"

getTeams ::
  APIClientEffs sig m =>
  ApiOpts ->
  m [CoreTypes.Team]
getTeams apiOpts = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  resp <-
    context "Retrieving teams" $
      req GET (teamsURLEndpoint baseUrl) NoReqBody jsonResponse baseOpts
  pure (responseBody resp)

addTeamProjectsURLEndpoint :: Url 'Https -> Text -> Url 'Https
addTeamProjectsURLEndpoint baseUrl teamId = baseUrl /: "api" /: "teams" /: teamId /: "projects"

addTeamProjects ::
  APIClientEffs sig m =>
  ApiOpts ->
  Int ->
  CoreTypes.AddTeamProjectsRequest ->
  m CoreTypes.AddTeamProjectsResponse
addTeamProjects apiOpts teamId addProjectsReq = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  resp <-
    context "Adding projects to team" $
      req PUT (addTeamProjectsURLEndpoint baseUrl $ toText teamId) (ReqBodyJson addProjectsReq) jsonResponse baseOpts
  pure (responseBody resp)

deleteReleaseGroupURLEndpoint :: Url 'Https -> Text -> Url 'Https
deleteReleaseGroupURLEndpoint baseUrl releaseGroupId = baseUrl /: "api" /: "project_group" /: releaseGroupId

deleteReleaseGroup ::
  APIClientEffs sig m =>
  ApiOpts ->
  Int ->
  m ()
deleteReleaseGroup apiOpts releaseGroupId = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  void $
    context "Deleting release group" $
      req DELETE (deleteReleaseGroupURLEndpoint baseUrl $ toText releaseGroupId) NoReqBody ignoreResponse baseOpts

specifiedReleaseGroupReleaseURLEndpoint :: Url 'Https -> Text -> Text -> Url 'Https
specifiedReleaseGroupReleaseURLEndpoint baseUrl releaseGroupId releaseId = baseUrl /: "api" /: "project_group" /: releaseGroupId /: "release" /: releaseId

deleteReleaseGroupRelease ::
  APIClientEffs sig m =>
  ApiOpts ->
  Int ->
  Int ->
  m ()
deleteReleaseGroupRelease apiOpts releaseGroupId releaseId = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  void $
    context "Deleting release group release" $
      req DELETE (specifiedReleaseGroupReleaseURLEndpoint baseUrl (toText releaseGroupId) $ toText releaseId) NoReqBody ignoreResponse baseOpts

updateReleaseGroupRelease ::
  APIClientEffs sig m =>
  ApiOpts ->
  Int ->
  Int ->
  CoreTypes.UpdateReleaseRequest ->
  m CoreTypes.ReleaseGroupRelease
updateReleaseGroupRelease apiOpts releaseGroupId releaseId updateReq = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  resp <-
    context "Updating release group release" $
      req PUT (specifiedReleaseGroupReleaseURLEndpoint baseUrl (toText releaseGroupId) $ toText releaseId) (ReqBodyJson updateReq) jsonResponse baseOpts
  pure (responseBody resp)

releaseGroupURLEndpoint :: Url 'Https -> Url 'Https
releaseGroupURLEndpoint baseUrl = baseUrl /: "api" /: "project_group"

createReleaseGroup ::
  APIClientEffs sig m =>
  ApiOpts ->
  CoreTypes.CreateReleaseGroupRequest ->
  m CoreTypes.CreateReleaseGroupResponse
createReleaseGroup apiOpts createReleaseGroupReq = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  resp <-
    context "Creating release group" $
      req POST (releaseGroupURLEndpoint baseUrl) (ReqBodyJson createReleaseGroupReq) jsonResponse baseOpts
  pure (responseBody resp)

getReleaseGroups ::
  APIClientEffs sig m =>
  ApiOpts ->
  m [CoreTypes.ReleaseGroup]
getReleaseGroups apiOpts = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  resp <-
    context "Retrieving release groups" $
      req GET (releaseGroupURLEndpoint baseUrl) NoReqBody jsonResponse baseOpts
  pure (responseBody resp)

releaseGroupReleaseURLEndpoint :: Url 'Https -> Text -> Url 'Https
releaseGroupReleaseURLEndpoint baseUrl releaseGroupId = baseUrl /: "api" /: "project_group" /: releaseGroupId /: "release"

getReleaseGroupReleases ::
  APIClientEffs sig m =>
  ApiOpts ->
  Int ->
  m [CoreTypes.ReleaseGroupRelease]
getReleaseGroupReleases apiOpts releaseGroupId = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  resp <-
    context "Retrieving release group releases" $
      req GET (releaseGroupReleaseURLEndpoint baseUrl $ toText releaseGroupId) NoReqBody jsonResponse baseOpts
  pure (responseBody resp)

createReleaseGroupRelease ::
  APIClientEffs sig m =>
  ApiOpts ->
  Int ->
  ReleaseGroupReleaseRevision ->
  m CoreTypes.ReleaseGroupRelease
createReleaseGroupRelease apiOpts releaseGroupId createReleaseReq = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  resp <-
    context "Creating release group release" $
      req POST (releaseGroupReleaseURLEndpoint baseUrl $ toText releaseGroupId) (ReqBodyJson createReleaseReq) jsonResponse baseOpts
  pure (responseBody resp)

releaseGroupReleaseLookupURLEndpoint :: Url 'Https -> Url 'Https
releaseGroupReleaseLookupURLEndpoint baseUrl = baseUrl /: "api" /: "cli" /: "project_group" /: "release_lookup"

-- | Resolve a release group title + release title to their numeric ids in a
-- single request. Core filters in the database and returns only the ids, so the
-- CLI avoids fetching and client-side filtering every release group and release.
resolveReleaseGroupRelease ::
  APIClientEffs sig m =>
  ApiOpts ->
  Text ->
  Text ->
  m CoreTypes.ReleaseGroupReleaseLookup
resolveReleaseGroupRelease apiOpts releaseGroupTitle releaseTitle = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  let opts =
        "releaseGroupTitle"
          =: releaseGroupTitle
          <> "releaseTitle"
            =: releaseTitle
  resp <-
    context "Resolving release group release" $
      req GET (releaseGroupReleaseLookupURLEndpoint baseUrl) NoReqBody jsonResponse (baseOpts <> opts)
  pure (responseBody resp)

releaseGroupReportURLEndpoint :: Url 'Https -> Int -> Int -> ReportOutputFormat -> Url 'Https
releaseGroupReportURLEndpoint baseUrl releaseGroupId releaseId format =
  baseUrl /: "api" /: "v2" /: "project_group" /: toText releaseGroupId /: "release" /: toText releaseId /: "attribution" /: formatSegment
  where
    formatSegment :: Text
    formatSegment = case format of
      ReportCSV -> "CSV"
      ReportCycloneDXJSON -> "CYCLONEDX_JSON"
      ReportCycloneDXXML -> "CYCLONEDX_XML"
      ReportHTML -> "HTML"
      ReportJson -> "JSON"
      ReportMarkdown -> "MD"
      ReportPlainText -> "TXT"
      ReportSpdx -> "SPDX"
      ReportSpdxJSON -> "SPDX_JSON"
      ReportSpdx3JSON -> "SPDX3_JSON"

-- | FOSSA leaves out whatever a release group report doesn't ask for. These
-- match what it puts in the same format of a project's report by default.
releaseGroupReportOpts :: ReportOutputFormat -> Option scheme
releaseGroupReportOpts format =
  foldMap (\section -> ("include" <> section) =: True) sections
    <> foldMap ("dependencyInfoOptions[]" =:) dependencyInfo
  where
    sections :: [Text]
    sections =
      ["DirectDependencies", "DeepDependencies", "HashAndVersionData"]
        <> unlessJson
          [ "ProjectLicense"
          , "LicenseScan"
          , "CopyrightList"
          , "NoticeFiles"
          , "DependencySummary"
          , "SnippetDependencies"
          , "VendoredDependencies"
          , "FOSSADependencies"
          , "OpenVulnerabilities"
          , "ClosedVulnerabilities"
          , "SupportStatus"
          , "FileMatches"
          , "ConcludedLicenses"
          , "NonLicenseCopyrights"
          , "PackageLabels"
          ]

    dependencyInfo :: [Text]
    dependencyInfo =
      ["PackageDownloadUrl", "FullTextLicense", "Copyrights", "IssueNotes", "DependencyPaths"]
        <> unlessJson
          [ "Authors"
          , "Description"
          , "ProjectUrl"
          , "Source"
          , "License"
          , "OtherLicenses"
          , "FilePath"
          , "Project"
          , "ConcludedLicense"
          , "LicenseFileURL"
          , "CustomTextLicense"
          ]

    unlessJson :: [Text] -> [Text]
    unlessJson options = if format == ReportJson then [] else options

queueReleaseGroupReport ::
  APIClientEffs sig m =>
  ApiOpts ->
  Int ->
  Int ->
  ReportOutputFormat ->
  m CoreTypes.QueuedReport
queueReleaseGroupReport apiOpts releaseGroupId releaseId format = do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  config <- setMgrFromReader
  -- FOSSA emails the report unless the delivery is "download".
  let opts = baseOpts <> "delivery" =: ("download" :: Text) <> releaseGroupReportOpts format
      -- FOSSA starts another report each time it gets this request.
      sendOnce =
        config
          { httpConfigRetryPolicy = limitRetries 0
          , httpConfigAltManager = (\mgr -> mgr{HTTP.mRetryableException = const False}) <$> httpConfigAltManager config
          }
  resp <-
    context "Queueing release group report" . sendIO . try . Req.runReq sendOnce $
      Req.req GET (releaseGroupReportURLEndpoint baseUrl releaseGroupId releaseId format) NoReqBody jsonResponse opts
  responseBody <$> tagError mangleError resp

jobStatusURLEndpoint :: Url 'Https -> Url 'Https
jobStatusURLEndpoint baseUrl = baseUrl /: "api" /: "jobs" /: "status"

getJobStatus ::
  APIClientEffs sig m =>
  ApiOpts ->
  CoreTypes.JobToken ->
  m CoreTypes.JobStatus
getJobStatus apiOpts job@(CoreTypes.JobToken token) = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  resp <-
    context "Retrieving job status" $
      req GET (jobStatusURLEndpoint baseUrl) NoReqBody jsonResponse (baseOpts <> "jobs[]" =: token)
  -- FOSSA leaves out a job it can't find, and it may not find a new one right away.
  pure . fromMaybe CoreTypes.JobPending . Map.lookup job . CoreTypes.jobStatuses $ responseBody resp

getReleaseGroupReport ::
  APIClientEffs sig m =>
  ApiOpts ->
  CoreTypes.ReportId ->
  ReportOutputFormat ->
  m Text
getReleaseGroupReport apiOpts (CoreTypes.ReportId reportId) format = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  resp <-
    -- The HTTP client doesn't handle a connection that drops partway through the report.
    fatalOnSomeException' InternalException "Downloading release group report" $
      reqCb GET (baseUrl /: "attribution" /: reportId) NoReqBody lbsResponse (baseOpts <> "download" =: True) (pure . withoutKeyOnRedirect)
  -- FOSSA redirects to a stored report, and answers with a web page when there isn't one.
  let landed = HTTP.path . HTTP.getOriginalRequest $ Req.toVanillaResponse resp
  when (encodeUtf8 ("/attribution/" <> reportId) `BS.isSuffixOf` landed) $
    fatalText "FOSSA returned a web page instead of the report"
  case format of
    ReportJson -> decodeUtf8 . Aeson.encode @Attr.Attribution <$> tagError JsonDeserializeError (Aeson.eitherDecode $ responseBody resp)
    _ -> pure . decodeUtf8 $ responseBody resp
  where
    -- The signed URL that FOSSA redirects to rejects requests that carry an API key.
    withoutKeyOnRedirect :: HTTP.Request -> HTTP.Request
    withoutKeyOnRedirect request = request{HTTP.shouldStripHeaderOnRedirect = (== "Authorization")}

updateProjectURLEndpoint :: Url 'Https -> Text -> Url 'Https
updateProjectURLEndpoint baseUrl locator = baseUrl /: "api" /: "projects" /: locator

updateProject ::
  APIClientEffs sig m =>
  ApiOpts ->
  Text ->
  CoreTypes.UpdateProjectRequest ->
  m CoreTypes.Project
updateProject apiOpts locator updateReq = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  resp <-
    context "Updating project" $
      req PUT (updateProjectURLEndpoint baseUrl locator) (ReqBodyJsonCompat updateReq) jsonResponse baseOpts
  pure (responseBody resp)

updateRevisionURLEndpoint :: Url 'Https -> Text -> Url 'Https
updateRevisionURLEndpoint baseUrl revisionLocator = baseUrl /: "api" /: "revisions" /: revisionLocator

updateRevision ::
  APIClientEffs sig m =>
  ApiOpts ->
  Text ->
  CoreTypes.UpdateRevisionRequest ->
  m CoreTypes.Revision
updateRevision apiOpts revisionLocator updateReq = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  resp <-
    context "Updating revision" $
      req PATCH (updateRevisionURLEndpoint baseUrl revisionLocator) (ReqBodyJson updateReq) jsonResponse baseOpts
  pure (responseBody resp)

-- Get project using Core's main endpoint
getProjectV2URLEndpoint :: Url 'Https -> Text -> Url 'Https
getProjectV2URLEndpoint baseUrl locator = baseUrl /: "api" /: "projects" /: locator

getProjectV2 ::
  APIClientEffs sig m =>
  ApiOpts ->
  Text ->
  m CoreTypes.Project
getProjectV2 apiOpts locator = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  resp <-
    context "Get project" $
      req GET (getProjectV2URLEndpoint baseUrl locator) NoReqBody jsonResponse baseOpts
  pure (responseBody resp)

getOrgLabelsURLEndpoint :: Url 'Https -> Url 'Https
getOrgLabelsURLEndpoint baseUrl = baseUrl /: "api" /: "organizations" /: "labels"

getOrgLabels ::
  APIClientEffs sig m =>
  ApiOpts ->
  m CoreTypes.Labels
getOrgLabels apiOpts = fossaReq $ do
  (baseUrl, baseOpts) <- useApiOpts apiOpts
  resp <-
    context "Retrieving organization labels" $
      req GET (getOrgLabelsURLEndpoint baseUrl) NoReqBody jsonResponse baseOpts
  pure (responseBody resp)
