{-# LANGUAGE QuasiQuotes #-}

module Go.GomodSpec (spec) where

import Control.Algebra (run)
import Data.Function ((&))
import Data.Map.Strict qualified as Map
import Data.SemVer (version)
import Data.SemVer.Internal (Identifier (..))
import Data.Text (Text, empty)
import Data.Text.IO qualified as TIO
import DepTypes (DepType (GoType), Dependency (..), VerConstraint (CEq))
import Effect.Grapher (direct, evalGrapher)
import Graphing (Graphing (..))
import Strategy.Go.Gomod (Gomod (..), PackageVersion (..), Require (..), buildGraph, gomodParser)
import Strategy.Go.Types (graphingGolang)
import Test.Hspec (Spec, describe, it, runIO, shouldBe)
import Test.Hspec.Megaparsec (shouldFailOn, shouldParse)
import Text.Megaparsec (runParser)
import Text.RawString.QQ (r)

-- Helpers for building fixtures.

semver :: Int -> Int -> Int -> PackageVersion
semver x y z = Semantic $ version x y z [] []

dep :: Text -> Text -> Dependency
dep name revision =
  Dependency
    { dependencyType = GoType
    , dependencyName = name
    , dependencyVersion = Just (CEq revision)
    , dependencyLocations = []
    , dependencyEnvironments = mempty
    , dependencyTags = Map.empty
    }

-- Fixtures for testing.

trivialGomod :: Gomod
trivialGomod =
  Gomod
    { modName = "github.com/my/package"
    , modRequires =
        [ Require "github.com/pkg/one" (semver 1 0 0)
        , Require "github.com/pkg/two/v2" (semver 2 0 0)
        , Require "github.com/pkg/three/v3" (semver 3 0 0)
        ]
    , modReplaces = Map.fromList [("github.com/pkg/two/v2", Require "github.com/pkg/overridden" (NonCanonical "overridden"))]
    , modLocalReplaces = Map.empty
    , modExcludes = []
    }

trivialGraph :: Graphing Dependency
trivialGraph = run . evalGrapher $ do
  direct $ dep "github.com/pkg/one" "v1.0.0"
  direct $ dep "github.com/pkg/overridden" "overridden"
  direct $ dep "github.com/pkg/three/v3" "v3.0.0"

emptyGomod :: Gomod
emptyGomod =
  Gomod
    { modName = ""
    , modRequires = []
    , modReplaces = Map.empty
    , modLocalReplaces = Map.empty
    , modExcludes = []
    }

localReplaceGomod :: Gomod
localReplaceGomod =
  Gomod
    { modName = "github.com/my/package"
    , modRequires =
        [ Require "github.com/pkg/one" (semver 1 0 0)
        , Require "github.com/pkg/two/v2" (semver 2 0 0)
        , Require "github.com/pkg/three/v3" (semver 3 0 0)
        ]
    , modReplaces = Map.empty
    , modLocalReplaces = Map.fromList [("github.com/pkg/two/v2", "./foo")]
    , modExcludes = []
    }

localReplaceGraph :: Graphing Dependency
localReplaceGraph = run . evalGrapher $ do
  direct $ dep "github.com/pkg/one" "v1.0.0"
  direct $ dep "github.com/pkg/three/v3" "v3.0.0"

edgeCaseGomod :: Gomod
edgeCaseGomod =
  Gomod
    { modName = "test/package"
    , modRequires =
        [ Require "repo/name/A" (semver 1 0 0)
        , Require "repo/B" (Pseudo "000000000002")
        , Require "repo/C" (semver 1 1 0)
        , Require "repo/name/D" (semver 4 0 0)
        , Require "repo/E" (Semantic $ version 8 0 0 [] [IText "incompatible"])
        , Require "repo/F_underscore" (semver 1 0 0)
        ]
    , modReplaces =
        Map.fromList
          [ ("repo/B", Require "alias/repo/B" $ semver 0 1 0)
          , ("repo/C", Require "alias/repo/C" $ Pseudo "000000000003")
          , ("repo/E", Require "alias/repo/E" $ Pseudo "000000000005")
          , ("repo/F_underscore", Require "repo/F_underscore" $ semver 2 0 0)
          ]
    , modLocalReplaces =
        Map.fromList
          [ ("foo", "../foo")
          , ("bar", "/foo/bar/baz")
          ]
    , modExcludes =
        [ Require "repo/B" (semver 0 9 0)
        , Require "repo/C" (semver 1 0 0)
        , Require "repo/name/D" (semver 3 0 0)
        ]
    }

versionsGomod :: Gomod
versionsGomod =
  Gomod
    { modName = "github.com/hashicorp/nomad"
    , modRequires =
        [ Require
            { reqPackage = "github.com/containerd/go-cni"
            , reqVersion = Pseudo "d20b7eebc7ee"
            }
        , Require
            { reqPackage = "gopkg.in/tomb.v2"
            , reqVersion = Pseudo "14b3d72120e8"
            }
        , Require
            { reqPackage = "github.com/docker/docker"
            , reqVersion = Pseudo "7f8b4b621b5d"
            }
        , Require
            { reqPackage = "github.com/containernetworking/plugins"
            , reqVersion = Pseudo "2d6d46d308b2"
            }
        , Require
            { reqPackage = "github.com/ryanuber/columnize"
            , reqVersion = Pseudo "abc90934186a"
            }
        , Require
            { reqPackage = "github.com/opencontainers/runc"
            , reqVersion = Semantic (version 1 0 0 [IText "rc92"] [])
            }
        , Require
            { reqPackage = "honnef.co/go/tools"
            , reqVersion = Semantic (version 0 0 1 [INum 2020, INum 1, INum 4] [])
            }
        , Require
            { reqPackage = "hub.com/docker/distribution"
            , reqVersion = Semantic (version 2 7 1 [] [IText "incompatible"])
            }
        ]
    , modReplaces = mempty
    , modLocalReplaces = mempty
    , modExcludes = []
    }

versionsGraph :: Graphing Dependency
versionsGraph = run . evalGrapher $ do
  direct $ dep "github.com/containerd/go-cni" "d20b7eebc7ee"
  direct $ dep "gopkg.in/tomb.v2" "14b3d72120e8"
  direct $ dep "github.com/docker/docker" "7f8b4b621b5d"
  direct $ dep "github.com/containernetworking/plugins" "2d6d46d308b2"
  direct $ dep "github.com/ryanuber/columnize" "abc90934186a"
  direct $ dep "github.com/opencontainers/runc" "v1.0.0-rc92"
  direct $ dep "honnef.co/go/tools" "v0.0.1-2020.1.4"
  direct $ dep "hub.com/docker/distribution" "v2.7.1"

-- Actual test logic.

spec :: Spec
spec = do
  spec_buildGraph
  spec_parse
  spec_ignoreCarriageReturn
  spec_ignorePunctuationPath

spec_buildGraph :: Spec
spec_buildGraph =
  describe "buildGraph" $ do
    it "constructs a trivial graph and performs overrides" $ do
      let result = buildGraph trivialGomod & graphingGolang & run
      result `shouldBe` trivialGraph

    it "renders different kinds of versions correctly" $ do
      let result = buildGraph versionsGomod & graphingGolang & run
      result `shouldBe` versionsGraph

    it "does not include locally replaced modules" $ do
      let result = buildGraph localReplaceGomod & graphingGolang & run
      result `shouldBe` localReplaceGraph

    -- The packages `go mod edit -json` (Go 1.25.0) lists for go.mod.ignore.
    it "reports the requirements of a go.mod with ignore directives" $ do
      let result = buildGraph gomodWithIgnore & graphingGolang & run
      result `shouldBe` ignoreGraph

spec_parse :: Spec
spec_parse = do
  trivialInput <- runIO (TIO.readFile "test/Go/testdata/go.mod.trivial")
  edgecaseInput <- runIO (TIO.readFile "test/Go/testdata/go.mod.edgecases")
  versionsInput <- runIO (TIO.readFile "test/Go/testdata/go.mod.versions")
  -- Written by `go mod edit -fmt` (Go 1.25.0).
  ignoreInput <- runIO (TIO.readFile "test/Go/testdata/go.mod.ignore")

  describe "gomod parser" $ do
    it "parses a trivial example" $ do
      runParser gomodParser "" trivialInput `shouldParse` trivialGomod

    it "parses empty go.mod" $ do
      runParser gomodParser "" Data.Text.empty `shouldParse` emptyGomod

    it "parses each edge case" $ do
      runParser gomodParser "" edgecaseInput `shouldParse` edgeCaseGomod

    it "parses different kinds of module versions" $ do
      runParser gomodParser "" versionsInput `shouldParse` versionsGomod

    it "parses without failure when retract statements are included" $ do
      runParser gomodParser "" goModWithSingleRetract `shouldParse` gomodWithRetract
      runParser gomodParser "" goModWithMultipleRetract `shouldParse` gomodWithRetract
      runParser gomodParser "" goModWithMultipleRetractListLike `shouldParse` gomodWithRetract
      runParser gomodParser "" goModWithMultipleRetractComb `shouldParse` gomodWithRetract

    it "parses without failure when retract statements are included with comments" $ do
      runParser gomodParser "" goModWithRetractComment `shouldParse` gomodWithRetract
      runParser gomodParser "" goModWithRetractComment2 `shouldParse` gomodWithRetract
      runParser gomodParser "" goModWithRetractComment3 `shouldParse` gomodWithRetract
      runParser gomodParser "" goModWithRetractComment4 `shouldParse` gomodWithRetract

    it "fails to parse invalid go.mod" $ do
      runParser gomodParser "" `shouldFailOn` "invalid input"

    -- The module directive may appear anywhere in the file; requiring it first
    -- used to fail with `unexpected "go 1.2" expecting "module" or end of input`.
    it "parses a go.mod whose module directive is not the first directive" $ do
      runParser gomodParser "" goModWithLateModule `shouldParse` gomodWithLateModule

    -- Old-style go.mod files use quoted strings for module paths and package names
    -- See https://go.dev/ref/mod#go-mod-file-lexical: "Identifiers and strings are interchangeable"
    it "parses old-style go.mod with quoted package names" $ do
      runParser gomodParser "" goModWithQuotedNames `shouldParse` gomodWithQuotedNames

    -- Module path elements may contain '~' (https://go.dev/ref/mod#go-mod-file-ident),
    -- as sourcehut paths do; these used to fail with `unexpected '~'`.
    it "parses module paths containing a tilde" $ do
      runParser gomodParser "" goModWithTildePaths `shouldParse` gomodWithTildePaths

    -- Go 1.25 added the ignore directive; it used to fail with `unexpected 'i'`.
    it "parses ignore directives" $ do
      runParser gomodParser "" ignoreInput `shouldParse` gomodWithIgnore
      runParser gomodParser "" goModWithIgnoreEdgeCases `shouldParse` gomodWithIgnoreEdgeCases

    -- Go 1.25.0 rejects each of these with "ignore directive expects exactly one
    -- argument", "invalid quoted string" or "unexpected newline in string".
    it "fails on ignore directives Go rejects" $ do
      runParser gomodParser "" `shouldFailOn` "module m\nignore a b\n"
      runParser gomodParser "" `shouldFailOn` "module m\nignore\n"
      runParser gomodParser "" `shouldFailOn` "module m\nignore `a`\n"
      runParser gomodParser "" `shouldFailOn` "module m\nignore a'b\n"
      runParser gomodParser "" `shouldFailOn` "module m\nignore \"a\n"
      runParser gomodParser "" `shouldFailOn` "module m\nignore ,x\n"
      -- "(" after `ignore` always opens a block, and ")" at the start of a
      -- block line always closes it, so neither is a path there.
      runParser gomodParser "" `shouldFailOn` "module m\nignore (\n"
      runParser gomodParser "" `shouldFailOn` "module m\nignore (\n\t)\n)\n"
      runParser gomodParser "" `shouldFailOn` "module m\nignore (\n\t./a ./b\n)\n"
      -- An unclosed ignore block must not take in the require block after it.
      runParser gomodParser "" `shouldFailOn` "module m\nignore (\n\t./a\nrequire (\n\tx.org/y v1.0.0\n)\n"

gomodWithRetract :: Gomod
gomodWithRetract =
  Gomod
    { modName = "github.com/some/some"
    , modRequires =
        [ Require
            { reqPackage = "github.com/some/some"
            , reqVersion = Semantic (version 1 44 263 [] [])
            }
        ]
    , modReplaces = mempty
    , modLocalReplaces = mempty
    , modExcludes = []
    }

goModWithSingleRetract :: Text
goModWithSingleRetract =
  [r|module github.com/some/some

go 1.19

require (
	github.com/some/some v1.44.263
)

retract v0.76.2
|]

goModWithMultipleRetract :: Text
goModWithMultipleRetract =
  [r|module github.com/some/some

go 1.19

require (
	github.com/some/some v1.44.263
)

retract (
	v0.76.2
	v0.76.1
	v0.65.0
)
|]

goModWithMultipleRetractListLike :: Text
goModWithMultipleRetractListLike =
  [r|module github.com/some/some

go 1.19

require (
	github.com/some/some v1.44.263
)

retract [v0.76.2, v0.76.3] 
|]

goModWithMultipleRetractComb :: Text
goModWithMultipleRetractComb =
  [r|module github.com/some/some

go 1.19

require (
	github.com/some/some v1.44.263
)

retract (
	v0.76.2
	v0.76.1
	v0.65.0
  [v0.10.1, v0.10.2]
)|]

goModWithRetractComment :: Text
goModWithRetractComment =
  [r|module github.com/some/some

require (
	github.com/some/some v1.44.263
)

retract v0.76.2 // comment.
|]

goModWithRetractComment2 :: Text
goModWithRetractComment2 =
  [r|module github.com/some/some

require (
	github.com/some/some v1.44.263
)

retract  [v0.10.1, v0.10.2] // some comment
|]

goModWithRetractComment3 :: Text
goModWithRetractComment3 =
  [r|module github.com/some/some

require (
	github.com/some/some v1.44.263
)

retract (
	v0.76.2 // some comment.
	v0.76.1
	v0.65.0
)|]

goModWithRetractComment4 :: Text
goModWithRetractComment4 =
  [r|module github.com/some/some

require (
	github.com/some/some v1.44.263
)

retract (
	v0.76.2 // some comment
	v0.76.1
	v0.65.0
  [v0.10.1, v0.10.2] // some comment
)|]

-- Old-style go.mod with quoted strings (pre-Go 1.12 format)
-- See https://go.dev/ref/mod#go-mod-file-lexical
goModWithQuotedNames :: Text
goModWithQuotedNames =
  [r|module "gopkg.in/yaml.v3"

require (
	"gopkg.in/check.v1" v0.0.0-20161208181325-20d25e280405
)
|]

gomodWithQuotedNames :: Gomod
gomodWithQuotedNames =
  Gomod
    { modName = "gopkg.in/yaml.v3"
    , modRequires =
        [ Require
            { reqPackage = "gopkg.in/check.v1"
            , reqVersion = Pseudo "20d25e280405"
            }
        ]
    , modReplaces = mempty
    , modLocalReplaces = mempty
    , modExcludes = []
    }

-- The module directive after the require/replace blocks, with the leading
-- line being a commented-out module directive.
goModWithLateModule :: Text
goModWithLateModule =
  [r|//module github.com/some/other

go 1.26.0

require (
	github.com/some/some v1.44.263
	github.com/some/local v0.1.0
)

replace github.com/some/local => ../local

module github.com/some/some
|]

gomodWithLateModule :: Gomod
gomodWithLateModule =
  Gomod
    { modName = "github.com/some/some"
    , modRequires =
        [ Require
            { reqPackage = "github.com/some/some"
            , reqVersion = Semantic (version 1 44 263 [] [])
            }
        , Require
            { reqPackage = "github.com/some/local"
            , reqVersion = Semantic (version 0 1 0 [] [])
            }
        ]
    , modReplaces = mempty
    , modLocalReplaces = Map.fromList [("github.com/some/local", "../local")]
    , modExcludes = []
    }

-- sourcehut module paths (`git.sr.ht/~user/repo`) contain a '~' in a path element.
goModWithTildePaths :: Text
goModWithTildePaths =
  [r|module git.sr.ht/~someone/app

go 1.22

require (
	git.sr.ht/~sbinet/gg v0.7.0 // indirect
	git.sr.ht/~jackmordaunt/go-toast/v2 v2.0.3
)

replace git.sr.ht/~sbinet/gg => git.sr.ht/~someone/gg v0.7.1
|]

gomodWithTildePaths :: Gomod
gomodWithTildePaths =
  Gomod
    { modName = "git.sr.ht/~someone/app"
    , modRequires =
        [ Require
            { reqPackage = "git.sr.ht/~sbinet/gg"
            , reqVersion = Semantic (version 0 7 0 [] [])
            }
        , Require
            { reqPackage = "git.sr.ht/~jackmordaunt/go-toast/v2"
            , reqVersion = Semantic (version 2 0 3 [] [])
            }
        ]
    , modReplaces = Map.fromList [("git.sr.ht/~sbinet/gg", Require "git.sr.ht/~someone/gg" (Semantic (version 0 7 1 [] [])))]
    , modLocalReplaces = mempty
    , modExcludes = []
    }

gomodWithIgnore :: Gomod
gomodWithIgnore =
  Gomod
    { modName = "example.com/ignored"
    , modRequires =
        [ Require "github.com/google/uuid" (semver 1 6 0)
        , Require "golang.org/x/text" (semver 0 3 7)
        ]
    , modReplaces = Map.fromList [("golang.org/x/text", Require "golang.org/x/text" (semver 0 14 0))]
    , modLocalReplaces = mempty
    , modExcludes = []
    }

ignoreGraph :: Graphing Dependency
ignoreGraph = run . evalGrapher $ do
  direct $ dep "github.com/google/uuid" "v1.6.0"
  direct $ dep "golang.org/x/text" "v0.14.0"

-- Go 1.25.0 reads these ignore paths as "./a", "./b c", "c", "d<TAB>e", "./e",
-- "x\"y" and "é" (`go mod edit -json`), and still lists x.org/y.
goModWithIgnoreEdgeCases :: Text
goModWithIgnoreEdgeCases =
  [r|module m
ignore ./a // c
ignore "./b c"
ignore ( // x
	c
	"d\te" // y

	./e//f
)
ignore ()
ignore "x\"y"
ignore "\u00e9"
require x.org/y v1.0.0
|]

gomodWithIgnoreEdgeCases :: Gomod
gomodWithIgnoreEdgeCases =
  Gomod
    { modName = "m"
    , modRequires = [Require "x.org/y" (semver 1 0 0)]
    , modReplaces = mempty
    , modLocalReplaces = mempty
    , modExcludes = []
    }

-- Go 1.25.0's lexer (readToken in modfile/read.go) skips '\r' like a space
-- between tokens, so `go mod edit -json` accepts each file below and lists
-- x.org/y v1.0.0 for it.
spec_ignoreCarriageReturn :: Spec
spec_ignoreCarriageReturn =
  describe "ignore directive with a carriage return between tokens" $ do
    it "parses `ignore\\r./a`" $
      runParser gomodParser "" "module m\nignore\r./a\nrequire x.org/y v1.0.0\n" `shouldParse` ignoreCrGomod
    it "parses `ignore\\r(` blocks" $
      runParser gomodParser "" "module m\nignore\r(\n./a\n)\nrequire x.org/y v1.0.0\n" `shouldParse` ignoreCrGomod
    it "parses `require\\rx.org/y`" $
      runParser gomodParser "" "module m\nrequire\rx.org/y v1.0.0\n" `shouldParse` ignoreCrGomod

ignoreCrGomod :: Gomod
ignoreCrGomod =
  Gomod
    { modName = "m"
    , modRequires = [Require "x.org/y" (semver 1 0 0)]
    , modReplaces = mempty
    , modLocalReplaces = mempty
    , modExcludes = []
    }

-- Go 1.25.0's lexer (readToken in modfile/read.go) reads each of "()[]{},"
-- as a token of its own, and parseLine/parseStmt pass it to the "ignore" case
-- of (*File).add as the one argument; parseString accepts it because it has no
-- quote. So `go mod edit -json` accepts each file below, lists
-- x.org/y v1.0.0 and reports the punctuation character as the ignored path.
spec_ignorePunctuationPath :: Spec
spec_ignorePunctuationPath =
  describe "ignore directive whose path is a punctuation token" $ do
    it "parses `ignore ,`" $
      runParser gomodParser "" "module m\nignore ,\nrequire x.org/y v1.0.0\n" `shouldParse` ignoreCrGomod
    it "parses `ignore )`" $
      runParser gomodParser "" "module m\nignore )\nrequire x.org/y v1.0.0\n" `shouldParse` ignoreCrGomod
    it "parses `ignore [`, `ignore ]`, `ignore {` and `ignore }`" $
      runParser gomodParser "" "module m\nignore [\nignore ]\nignore {\nignore }\nrequire x.org/y v1.0.0\n" `shouldParse` ignoreCrGomod
    it "parses an ignore block with `(`, `,`, `[`, `]`, `{` and `}` lines" $
      runParser gomodParser "" "module m\nignore (\n\t(\n\t,\n\t[\n\t]\n\t{\n\t}\n)\nrequire x.org/y v1.0.0\n" `shouldParse` ignoreCrGomod
