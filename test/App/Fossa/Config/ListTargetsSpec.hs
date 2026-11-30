module App.Fossa.Config.ListTargetsSpec (spec) where

import App.Fossa.Config.ListTargets (
  loadConfig,
  parser,
 )
import App.Fossa.Config.Utils (itShouldLoadFromTheConfiguredBaseDir)
import Test.Hspec (Spec, describe)

spec :: Spec
spec = do
  describe "loadConfig" $ do
    itShouldLoadFromTheConfiguredBaseDir parser loadConfig
