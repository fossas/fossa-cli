-- | State shared by every 'Control.Carrier.FossaApiClient.runFossaApiClient' call in one CLI run.
--
-- A command calls 'Control.Carrier.FossaApiClient.runFossaApiClient' separately in
-- each phase that talks to FOSSA. All of those calls read the same session, so they
-- reuse open connections and fetch the organization once.
module Control.Carrier.FossaApiClient.Session (
  FossaApiSession,
  newFossaApiSession,
  sessionManager,
  cachedOrganization,
  cacheOrganization,
) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Data.Default.Class (def)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Map (Map)
import Data.Map qualified as Map
import Fossa.API.Types (ApiOpts, Organization)
import Network.Connection (TLSSettings (TLSSettingsSimple, settingClientSupported))
import Network.HTTP.Client (Manager, ManagerSettings (managerResponseTimeout), newManager, responseTimeoutMicro)
import Network.HTTP.Client.TLS (mkManagerSettings)
import Network.TLS (EMSMode (AllowEMS), Supported (supportedExtendedMainSecret))

-- TODO: Use the default TLS settings.
-- AllowEMS is set so that we can talk to a few older servers that still require it.
-- As of 2024-10-24 we are free to revert this change, but it must stay until then.
-- After fixing the related errors, you should also be able to remove these deps from spectrometer.cabal:
--  1. crypton-connection
--  2. http-client-tls
--  3. data-default-class

data FossaApiSession = FossaApiSession
  { sessionManagerVar :: MVar (Maybe Manager)
  , sessionOrganizations :: IORef (Map ApiOpts Organization)
  }

newFossaApiSession :: IO FossaApiSession
newFossaApiSession = FossaApiSession <$> newMVar Nothing <*> newIORef Map.empty

-- | The session's connection manager. It is created on first use, so commands
-- that never contact FOSSA don't pay for it.
sessionManager :: FossaApiSession -> IO Manager
sessionManager FossaApiSession{sessionManagerVar} =
  modifyMVar sessionManagerVar $ \case
    Just mgr -> pure (Just mgr, mgr)
    Nothing -> do
      mgr <- newManager allowEMSManager
      pure (Just mgr, mgr)

-- | An organization doesn't change during a run, so it is fetched once per set
-- of API options.
cachedOrganization :: FossaApiSession -> ApiOpts -> IO (Maybe Organization)
cachedOrganization FossaApiSession{sessionOrganizations} apiOpts =
  Map.lookup apiOpts <$> readIORef sessionOrganizations

cacheOrganization :: FossaApiSession -> ApiOpts -> Organization -> IO ()
cacheOrganization FossaApiSession{sessionOrganizations} apiOpts org =
  atomicModifyIORef' sessionOrganizations $ \orgs -> (Map.insert apiOpts org orgs, ())

allowEMSManager :: ManagerSettings
allowEMSManager =
  (mkManagerSettings emsTLSSettings Nothing)
    { managerResponseTimeout = responseTimeoutMicro (60 * 1000000)
    }

emsTLSSettings :: TLSSettings
emsTLSSettings =
  case def of
    simple@TLSSettingsSimple{} -> simple{settingClientSupported = def{supportedExtendedMainSecret = AllowEMS}}
    otherSettings -> otherSettings
