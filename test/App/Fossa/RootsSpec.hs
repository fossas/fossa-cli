{-# LANGUAGE TemplateHaskell #-}

module App.Fossa.RootsSpec (
  spec,
) where

import App.Fossa.Roots (rootsToJson)
import Data.Aeson (encode)
import Discovery.Roots (ProjectRoot (..))
import Path (mkAbsDir, mkAbsFile)
import Test.Effect (it', shouldBe')
import Test.Hspec (Spec, describe)
import Types (DiscoveredProjectType (GradleProjectType))

spec :: Spec
spec = describe "App.Fossa.Roots" $ do
  it' "encodes a root as a dir/strategy/marker object" $
    let dir = $(mkAbsDir "/srv/gradle-root")
        marker = $(mkAbsFile "/srv/gradle-root/settings.gradle")
        root = ProjectRoot dir GradleProjectType marker
     in encode (rootsToJson [root])
          `shouldBe'` "[{\"dir\":\"/srv/gradle-root/\",\"marker\":\"/srv/gradle-root/settings.gradle\",\"strategy\":\"gradle\"}]"

  it' "encodes no roots as an empty array" $
    encode (rootsToJson []) `shouldBe'` "[]"
