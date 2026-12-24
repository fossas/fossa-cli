module App.Fossa.Config.SBOM.CommonSpec (spec) where

import App.Fossa.Config.Common (CacheAction (ReadOnly))
import App.Fossa.Config.SBOM.Common (SBOMFile (SBOMFile), getProjectRevision)
import App.Fossa.Config.Utils (shouldBeRevisionWithoutWarnings, withEmptySystemTempDir)
import App.Types (OverrideProject (OverrideProject))
import Control.Effect.Diagnostics (errorBoundary)
import Test.Effect (runTestEffects)
import Test.Hspec (Spec, describe, it)

spec :: Spec
spec =
  describe "getProjectRevision" $
    it "does not read the revision cache when a revision is given" $
      withEmptySystemTempDir . runTestEffects $ do
        let override = OverrideProject Nothing (Just "1.2.3") Nothing
        result <- errorBoundary $ getProjectRevision (SBOMFile "sbom.json") override ReadOnly
        result `shouldBeRevisionWithoutWarnings` "1.2.3"
