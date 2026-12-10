{-# LANGUAGE TemplateHaskell #-}

module Skills.SkillsSpec (
  spec,
) where

import Control.Carrier.Lift (sendIO)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Foldable (traverse_)
import Data.Map.Strict qualified as Map
import Data.String.Conversion (toText)
import Data.Text qualified as Text
import DepTypes (DepType (SkillType), Dependency (..), VerConstraint (CEq), originPathTag)
import Discovery.Walk (WalkStep (WalkContinue, WalkSkipAll))
import Graphing qualified
import Path (Abs, Dir, File, Path, Rel, mkRelDir, mkRelFile, parent, toFilePath, (</>))
import Path.IO (ensureDir)
import Strategy.Skills (SkillsProject (..), discoverVisitor, getDeps, parseSkillName)
import Strategy.Skills.ComputedHash (SkillFile (..), computedHash)
import Test.Effect (itWithTempDir', shouldBe')
import Test.Hspec (Spec, describe, it, shouldBe)
import Types (DependencyResults (..))

writeFiles :: Path Abs Dir -> [(Path Rel File, ByteString)] -> IO ()
writeFiles dir = traverse_ $ \(rel, content) -> do
  let file = dir </> rel
  ensureDir (parent file)
  BS.writeFile (toFilePath file) content

pdfSkillMd :: ByteString
pdfSkillMd = "---\nname: pdf\ndescription: Reads PDFs.\n---\n# PDF\n"

spec :: Spec
spec = do
  describe "parseSkillName" $ do
    it "reads the name from the frontmatter" $
      parseSkillName "---\nname: pdf\ndescription: Reads PDFs.\nmetadata:\n  internal: false\n---\n# PDF\n"
        `shouldBe` Just "pdf"

    it "allows a byte order mark and CRLF line endings" $
      parseSkillName "\xFEFF---\r\nname: pdf\r\ndescription: PDFs\r\n---\r\nbody\r\n" `shouldBe` Just "pdf"

    it "cleans the name up as Sparkle does" $
      parseSkillName "---\nname: \"  two\\n\\nlines\\u0007 \"\n---\n" `shouldBe` Just "two lines"

    it "finds no name without a frontmatter, a string name or a closing line" $ do
      parseSkillName "# PDF\n" `shouldBe` Nothing
      parseSkillName "---\nname: [pdf]\n---\n" `shouldBe` Nothing
      parseSkillName "---\nname: \"  \"\n---\n" `shouldBe` Nothing
      parseSkillName "---\ndescription: No name.\n---\n" `shouldBe` Nothing
      parseSkillName "---\nname: pdf\n" `shouldBe` Nothing

  describe "discoverVisitor" $ do
    itWithTempDir' "finds the skill folders right inside a skills folder" $ \dir -> do
      let skills = dir </> $(mkRelDir ".agents/skills")
      sendIO $
        writeFiles
          skills
          [ ($(mkRelFile "pdf/SKILL.md"), pdfSkillMd)
          , ($(mkRelFile "notes/README.md"), "not a skill")
          ]
      let pdf = skills </> $(mkRelDir "pdf")
          notes = skills </> $(mkRelDir "notes")
      found <- discoverVisitor skills [notes, pdf] []
      found `shouldBe'` ([SkillsProject skills [pdf]], WalkSkipAll)

    itWithTempDir' "skips other folders" $ \dir -> do
      let agents = dir </> $(mkRelDir ".agents")
          emptySkills = dir </> $(mkRelDir "skills")
      sendIO $ traverse_ ensureDir [agents </> $(mkRelDir "skills"), emptySkills </> $(mkRelDir "docs")]
      atAgents <- discoverVisitor agents [agents </> $(mkRelDir "skills")] []
      atAgents `shouldBe'` ([], WalkContinue)
      atEmptySkills <- discoverVisitor emptySkills [emptySkills </> $(mkRelDir "docs")] []
      atEmptySkills `shouldBe'` ([], WalkContinue)

  describe "getDeps" $
    itWithTempDir' "reports each named skill by its name, the start of its hash, and its SKILL.md" $ \dir -> do
      sendIO $
        writeFiles
          dir
          [ ($(mkRelFile "pdf/SKILL.md"), pdfSkillMd)
          , ($(mkRelFile "unnamed/SKILL.md"), "# No frontmatter\n")
          ]
      result <- getDeps (SkillsProject dir [dir </> $(mkRelDir "pdf"), dir </> $(mkRelDir "unnamed")])
      let revision = Text.take 12 (computedHash [SkillFile "SKILL.md" pdfSkillMd])
      Graphing.directList (dependencyGraph result)
        `shouldBe'` [ Dependency
                        { dependencyType = SkillType
                        , dependencyName = "pdf"
                        , dependencyVersion = Just (CEq revision)
                        , dependencyLocations = []
                        , dependencyEnvironments = mempty
                        , dependencyTags = Map.singleton originPathTag [toText (dir </> $(mkRelFile "pdf/SKILL.md"))]
                        }
                    ]
