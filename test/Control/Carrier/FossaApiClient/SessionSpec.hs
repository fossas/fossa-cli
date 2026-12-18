module Control.Carrier.FossaApiClient.SessionSpec (spec) where

import Control.Carrier.FossaApiClient.Session (cacheOrganization, cachedOrganization, newFossaApiSession)
import Fossa.API.Types (ApiKey (ApiKey), ApiOpts (apiOptsApiKey))
import Test.Fixtures qualified as Fixtures
import Test.Hspec (Spec, describe, it, shouldReturn)

spec :: Spec
spec = describe "organization cache" $ do
  it "is empty in a new session" $ do
    session <- newFossaApiSession
    cachedOrganization session Fixtures.apiOpts `shouldReturn` Nothing

  it "returns the organization cached for the same API options" $ do
    session <- newFossaApiSession
    cacheOrganization session Fixtures.apiOpts Fixtures.organization
    cachedOrganization session Fixtures.apiOpts `shouldReturn` Just Fixtures.organization

  it "keeps organizations for different API keys apart" $ do
    session <- newFossaApiSession
    cacheOrganization session Fixtures.apiOpts Fixtures.organization
    cachedOrganization session Fixtures.apiOpts{apiOptsApiKey = ApiKey "otherApiKey"} `shouldReturn` Nothing
