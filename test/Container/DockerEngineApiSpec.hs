module Container.DockerEngineApiSpec (spec) where

import Control.Carrier.DockerEngineApi (imageSizeFromInspect)
import Network.HTTP.Types (internalServerError500, notFound404, ok200)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec =
  describe "imageSizeFromInspect" $ do
    it "reads the size of an image the engine has" $
      imageSizeFromInspect "redis:alpine" ok200 "{\"Id\":\"sha256:0f2d\",\"RepoTags\":[\"redis:alpine\"],\"Size\":41219586}"
        `shouldBe` Right 41219586

    -- The engine answers for an image it does not have with a 404 and an error
    -- document in place of the image description.
    it "reports the engine's message for an image it does not have" $
      imageSizeFromInspect "redis:alpine" notFound404 "{\"message\":\"No such image: redis:alpine\"}"
        `shouldBe` Left "Docker engine could not inspect image redis:alpine (HTTP 404): No such image: redis:alpine"

    it "reports the body of an error that is not an error document" $
      imageSizeFromInspect "redis:alpine" internalServerError500 "upstream timed out"
        `shouldBe` Left "Docker engine could not inspect image redis:alpine (HTTP 500): upstream timed out"

    it "still reports an image description without a size" $
      imageSizeFromInspect "redis:alpine" ok200 "{\"Id\":\"sha256:0f2d\"}"
        `shouldBe` Left "Error in $: key \"Size\" not found"
