{-# LANGUAGE TemplateHaskell #-}

-- | Agent skills: folders holding a @SKILL.md@, installed into a folder named @skills@ for an
-- agent to read, such as @.agents/skills/pdf@ or @.claude/skills/pdf@.
--
-- An installed skill records neither where it came from nor a version, so its locator is the
-- @name@ from its @SKILL.md@ frontmatter and the first 12 characters of its content hash, such as
-- @skill+pdf$93c36952d884@. Sparkle finds the published version with that content and its owner.
module Strategy.Skills (
  discoverVisitor,
  mkProject,
  getDeps,
  parseSkillName,
  SkillsProject (..),
) where

import App.Fossa.Analyze.Types (AnalyzeProject (analyzeProjectStaticOnly), analyzeProject)
import Control.Applicative (optional)
import Control.Effect.Diagnostics (Diagnostics, Has, warn)
import Control.Monad (filterM)
import Data.Aeson (FromJSON (parseJSON), ToJSON, withObject, (.:))
import Data.Char (isControl)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.String.Conversion (toString, toText)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8With, encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Void (Void)
import Data.Yaml (decodeEither')
import DepTypes (
  DepType (SkillType),
  Dependency (..),
  VerConstraint (CEq),
  originPathTag,
 )
import Discovery.Walk (WalkStep (WalkContinue, WalkSkipAll))
import Effect.ReadFS (ReadFS, doesFileExist, readContentsBS)
import GHC.Generics (Generic)
import Graphing qualified
import Path (Abs, Dir, File, Path, dirname, mkRelFile, toFilePath, (</>))
import Strategy.Skills.ComputedHash (skillFolderHash)
import System.FilePath (dropTrailingPathSeparator)
import Text.Megaparsec (Parsec, anySingle, manyTill, parse)
import Text.Megaparsec.Char (char, eol, string)
import Types (
  DependencyResults (..),
  DiscoveredProject (..),
  DiscoveredProjectType (SkillsProjectType),
  GraphBreadth (Complete),
 )

-- | A folder named @skills@ and the skill folders in it.
data SkillsProject = SkillsProject
  { skillsDir :: Path Abs Dir
  , skillFolders :: [Path Abs Dir]
  }
  deriving (Eq, Ord, Show, Generic)

instance ToJSON SkillsProject

instance AnalyzeProject SkillsProject where
  analyzeProject _ = getDeps
  analyzeProjectStaticOnly _ = getDeps

-- | Agents install each skill as its own folder directly in their @skills@ folder, so only the
-- folders right below one count, and nothing deeper is looked at.
discoverVisitor :: Has ReadFS sig m => Path Abs Dir -> [Path Abs Dir] -> [Path Abs File] -> m ([SkillsProject], WalkStep)
discoverVisitor dir subdirs _ =
  if dirName dir /= "skills"
    then pure ([], WalkContinue)
    else do
      folders <- filterM (doesFileExist . skillFile) subdirs
      pure $
        if null folders
          then ([], WalkContinue)
          else ([SkillsProject dir folders], WalkSkipAll)

mkProject :: SkillsProject -> DiscoveredProject SkillsProject
mkProject project =
  DiscoveredProject
    { projectType = SkillsProjectType
    , projectBuildTargets = mempty
    , projectPath = skillsDir project
    , projectData = project
    }

getDeps :: (Has ReadFS sig m, Has Diagnostics sig m) => SkillsProject -> m DependencyResults
getDeps project = do
  skills <- catMaybes <$> traverse skillDependency (skillFolders project)
  pure
    DependencyResults
      { dependencyGraph = Graphing.directs skills
      , dependencyGraphBreadth = Complete
      , dependencyManifestFiles = map skillFile (skillFolders project)
      }

skillDependency :: (Has ReadFS sig m, Has Diagnostics sig m) => Path Abs Dir -> m (Maybe Dependency)
skillDependency folder = do
  name <- parseSkillName . decodeUtf8With lenientDecode <$> readContentsBS (skillFile folder)
  case name of
    Nothing -> do
      warn $ "Skipping the skill at " <> toText folder <> ": its SKILL.md frontmatter has no name"
      pure Nothing
    Just skillName -> do
      hash <- skillFolderHash folder
      pure $
        Just
          Dependency
            { dependencyType = SkillType
            , dependencyName = skillName
            , -- Sparkle keeps this many characters of the hash in a locator.
              dependencyVersion = Just (CEq (Text.take 12 hash))
            , dependencyLocations = []
            , dependencyEnvironments = mempty
            , dependencyTags = Map.singleton originPathTag [toText (skillFile folder)]
            }

skillFile :: Path Abs Dir -> Path Abs File
skillFile folder = folder </> $(mkRelFile "SKILL.md")

dirName :: Path Abs Dir -> Text
dirName = toText . dropTrailingPathSeparator . toFilePath . dirname

newtype SkillName = SkillName Text

instance FromJSON SkillName where
  parseJSON = withObject "SKILL.md frontmatter" $ \fields -> SkillName <$> fields .: "name"

-- | The @name@ in a @SKILL.md@ frontmatter, cleaned up as Sparkle cleans it up before recording
-- it, since the locator's name has to match Sparkle's exactly.
parseSkillName :: Text -> Maybe Text
parseSkillName skillMd = do
  yaml <- either (const Nothing) Just (parse frontmatter "SKILL.md" skillMd)
  SkillName name <- either (const Nothing) Just (decodeEither' (encodeUtf8 yaml))
  let cleaned = cleanUp name
  if Text.null cleaned then Nothing else Just cleaned

type Parser = Parsec Void Text

-- | The YAML between the opening @---@ line and the next line that starts with @---@.
frontmatter :: Parser Text
frontmatter = do
  _ <- optional (char '\xFEFF')
  _ <- string "---" *> eol
  yaml <- toText <$> manyTill anySingle (string "\n---")
  pure (fromMaybe yaml (Text.stripSuffix "\r" yaml))

-- | A run of newlines becomes one space, other control characters but tab are dropped, and the
-- ends are trimmed.
cleanUp :: Text -> Text
cleanUp = Text.strip . toText . go False . toString
  where
    go :: Bool -> String -> String
    go _ [] = []
    go afterNewline (c : rest) = case c of
      '\n' -> if afterNewline then go True rest else ' ' : go True rest
      _ -> if c == '\t' || not (isControl c) then c : go False rest else go afterNewline rest
