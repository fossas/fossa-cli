module App.Fossa.Config.CommonSpec (spec) where

import App.Fossa.Config.Common (CacheAction (ReadOnly), collectRevisionData)
import App.Fossa.Config.Utils (shouldBeRevisionWithoutWarnings, withEmptySystemTempDir)
import App.Types (BaseDir (BaseDir), OverrideProject (OverrideProject))
import Control.Effect.Diagnostics (errorBoundary)
import Test.Effect (runTestEffects, withTempDir)
import Test.Hspec (Spec, describe, it)

spec :: Spec
spec =
  describe "collectRevisionData" $
    -- A directory with no VCS and no `.fossa.revision` cache in the system
    -- temporary directory: `fossa test --revision` in a CI job separate from
    -- the one that ran `fossa analyze`.
    it "does not read the revision cache when a revision is given" $
      withEmptySystemTempDir . runTestEffects . withTempDir "fossa-no-vcs" $ \dir -> do
        let override = OverrideProject Nothing (Just "1.2.3") Nothing
        result <- errorBoundary $ collectRevisionData (BaseDir dir) Nothing ReadOnly override
        result `shouldBeRevisionWithoutWarnings` "1.2.3"
