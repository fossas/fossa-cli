{-# LANGUAGE DerivingStrategies #-}

module App.Fossa.Analyze.Project (
  ProjectResult (..),
  mkResult,
  shouldKeepUnreachableDeps,
  RawGraph (RawGraph, unRawGraph),
  PublishedGraph (PublishedGraph, unPublishedGraph),
) where

import App.Util (FileAncestry (..))
import Data.Map.Strict qualified as Map
import Data.String.Conversion (toString, toText)
import Data.Text (Text)
import DepTypes
import Graphing (Graphing)
import Graphing qualified
import Path
import Path.Extra (SomePath (SomeFile), tryMakeRelative)
import Types

-- | The resolution as discovered, including path-dependency enrichment; never pruned.
newtype RawGraph = RawGraph {unRawGraph :: Graphing Dependency}
  deriving stock (Eq, Ord, Show)

-- | The published dependency graph: pruned by 'mkResult', then enriched.
-- What is uploaded as the project.
newtype PublishedGraph = PublishedGraph {unPublishedGraph :: Graphing Dependency}
  deriving stock (Eq, Ord, Show)

mkResult :: Path Abs Dir -> DiscoveredProject n -> Maybe FileAncestry -> (DependencyResults) -> ProjectResult
mkResult basedir project pathPrefix dependencyResults =
  ProjectResult
    { projectResultType = projectType project
    , projectResultPath = projectPath project
    , projectResultUnprunedGraph = RawGraph graph
    , projectResultGraph =
        PublishedGraph
          ( -- FIXME: this is a hack to work around analyzers that aren't able to
            -- determine which dependencies are direct or have no edges. Without this hack, all of
            -- their dependencies would be filtered out. The real fix to this is to
            -- have a separate designation for "reachable" vs "direct" on nodes in a
            -- Graphing, where direct deps are inherently reachable.
            if null (Graphing.directList graph)
              || null (Graphing.edgesList graph)
              || shouldKeepUnreachableDeps (projectType project)
              then graph
              else Graphing.pruneUnreachable graph
          )
    , projectResultGraphBreadth = dependencyGraphBreadth dependencyResults
    , projectResultManifestFiles = prefixedManifestFiles
    }
  where
    graph = Graphing.gmap relocateOriginPaths (dependencyGraph dependencyResults)
    prefixedManifestFiles = map (SomeFile . originFile) (dependencyManifestFiles dependencyResults)
    originFile :: Path Abs File -> SomeBase File
    originFile = addPrefix (fileAncestryPath <$> pathPrefix) . tryMakeRelative basedir
    -- A dependency's own origin files get the same treatment as the project's manifest files.
    relocateOriginPaths :: Dependency -> Dependency
    relocateOriginPaths dep = dep{dependencyTags = Map.adjust (map relocate) originPathTag (dependencyTags dep)}
    relocate :: Text -> Text
    relocate path = maybe path (renderSomeFile . originFile) (parseAbsFile (toString path))
    renderSomeFile :: SomeBase File -> Text
    renderSomeFile (Abs file) = toText (toFilePath file)
    renderSomeFile (Rel file) = toText (toFilePath file)
    addPrefix :: Maybe (Path Rel Dir) -> SomeBase File -> SomeBase File
    addPrefix maybePrefix relativeFile =
      case (maybePrefix, relativeFile) of
        (Nothing, relFile) -> relFile
        (Just prefix, Rel relFile) -> Rel $ prefix </> relFile
        (Just _, Abs absFile) -> Abs absFile

data ProjectResult = ProjectResult
  { projectResultType :: DiscoveredProjectType
  , projectResultPath :: Path Abs Dir
  , projectResultUnprunedGraph :: RawGraph
  , projectResultGraph :: PublishedGraph
  , projectResultGraphBreadth :: GraphBreadth
  , projectResultManifestFiles :: [SomePath]
  }
  deriving (Show, Eq)

shouldKeepUnreachableDeps :: DiscoveredProjectType -> Bool
shouldKeepUnreachableDeps SwiftProjectType = True
shouldKeepUnreachableDeps GomodProjectType = True
shouldKeepUnreachableDeps _ = False
