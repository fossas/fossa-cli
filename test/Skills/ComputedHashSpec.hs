{-# LANGUAGE TemplateHaskell #-}

module Skills.ComputedHashSpec (
  spec,
) where

import Control.Carrier.Lift (sendIO)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Foldable (traverse_)
import Data.Text (Text)
import Path (Abs, Dir, File, Path, Rel, mkRelDir, mkRelFile, parent, toFilePath, (</>))
import Path.IO (createDirLink, ensureDir)
import Strategy.Skills.ComputedHash (SkillFile (..), computedHash, skillFolderHash)
import Test.Effect (itWithTempDir', shouldBe')
import Test.Hspec (Spec, describe, it, shouldBe, shouldNotBe)

-- | The hash of @docs/b.md@ holding @b\\n@ and @SKILL.md@ holding @a\\n@, from the skills README.
twoFilesHash :: Text
twoFilesHash = "b22c4d22aa319d2924312fa18fcbfedc88fa89c74dbd8f298c683e1caf7b7f24"

writeFiles :: Path Abs Dir -> [(Path Rel File, ByteString)] -> IO ()
writeFiles dir = traverse_ $ \(rel, content) -> do
  let file = dir </> rel
  ensureDir (parent file)
  BS.writeFile (toFilePath file) content

spec :: Spec
spec = do
  describe "computedHash" $ do
    it "matches the vectors in the skills README" $ do
      computedHash [] `shouldBe` "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
      computedHash [SkillFile "SKILL.md" "# hi\n"]
        `shouldBe` "93c36952d8843b33e68ae970ebabcc03e1687c9bb0dd1ecaf357060318952f55"
      computedHash [SkillFile "docs/b.md" "b\n", SkillFile "SKILL.md" "a\n"]
        `shouldBe` twoFilesHash

    it "turns CRLF into LF in text files" $
      computedHash [SkillFile "SKILL.md" "# hi\r\n"] `shouldBe` computedHash [SkillFile "SKILL.md" "# hi\n"]

    it "keeps CRLF in binary files" $
      computedHash [SkillFile "logo.png" "\0\r\n"] `shouldNotBe` computedHash [SkillFile "logo.png" "\0\n"]

    it "skips the files the installer leaves out" $
      computedHash
        [ SkillFile "SKILL.md" "a\n"
        , SkillFile "metadata.json" "{}"
        , SkillFile "docs/metadata.json/x.md" "x"
        , SkillFile "scripts/__pycache__/a.pyc" "\0"
        , SkillFile ".git/HEAD" "ref"
        ]
        `shouldBe` computedHash [SkillFile "SKILL.md" "a\n"]

    it "keeps a file named like an excluded folder" $
      computedHash [SkillFile "SKILL.md" "a\n", SkillFile "__pycache__" "x"]
        `shouldNotBe` computedHash [SkillFile "SKILL.md" "a\n"]

  describe "skillFolderHash" $ do
    itWithTempDir' "hashes the files the installer would write" $ \dir -> do
      sendIO $
        writeFiles
          dir
          [ ($(mkRelFile "SKILL.md"), "a\r\n")
          , ($(mkRelFile "docs/b.md"), "b\n")
          , ($(mkRelFile "docs/metadata.json"), "{}")
          , ($(mkRelFile "metadata.json"), "{}")
          , ($(mkRelFile ".git/HEAD"), "ref")
          , ($(mkRelFile "scripts/__pycache__/a.pyc"), "\0")
          ]
      hash <- skillFolderHash dir
      hash `shouldBe'` twoFilesHash

    itWithTempDir' "stops at a link back to a folder above" $ \dir -> do
      sendIO $ do
        writeFiles dir [($(mkRelFile "SKILL.md"), "a\n"), ($(mkRelFile "docs/b.md"), "b\n")]
        createDirLink dir (dir </> $(mkRelDir "docs/loop"))
      hash <- skillFolderHash dir
      hash `shouldBe'` twoFilesHash
