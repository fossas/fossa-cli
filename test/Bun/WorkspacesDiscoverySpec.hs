module Bun.WorkspacesDiscoverySpec (
  spec,
) where

import Control.Effect.Lift (sendIO)
import Data.Bifunctor (bimap)
import Data.Foldable (for_)
import Data.List (sort)
import Data.Text (Text)
import Data.Text.IO qualified as TIO
import Path (Abs, Dir, Path, stripProperPrefix, toFilePath)
import Strategy.Node (discover)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (normalise, takeDirectory, (</>))
import System.Info qualified as SysInfo
import Test.Effect (itWithTempDir', shouldBe')
import Test.Hspec (Spec, describe)
import Types (
  DiscoveredProject (projectPath, projectType),
  DiscoveredProjectType (BunProjectType, NpmProjectType),
 )

-- | A Bun project's package.json files, with the bun.lock that
-- @bun install --lockfile-only@ (Bun 1.5.0) wrote for them, and the projects
-- fossa should discover. Bun's list of packages (@bun pm ls --all --prod@) has
-- only the root's Bun project, so a package.json that the root's entries fold
-- into it is no separate npm project. A root's entry with a backslash folds
-- the workspaces Bun 1.5.0 reads it to list, and what the same entry written
-- with @/@ folds, which includes the directories that Bun leaves out. A
-- package.json under no entry is its own project. A project in a directory
-- named "project" has an entry that climbs out of it with "..".
data BunLayout = BunLayout
  { description :: String
  , files :: [(FilePath, Text)]
  , expected :: [(DiscoveredProjectType, FilePath)]
  }

layouts :: [BunLayout]
layouts =
  [ BunLayout
      "links members of a ? glob, \"packages\\\\a?\""
      [ ("bun.lock", "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"root\",\n      \"dependencies\": {\n        \"ms\": \"2.1.3\",\n      },\n    },\n    \"packages/ab\": {\n      \"name\": \"ab\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-odd\": \"3.0.1\",\n      },\n    },\n  },\n  \"packages\": {\n    \"ab\": [\"ab@workspace:packages/ab\"],\n\n    \"is-number\": [\"is-number@6.0.0\", \"\", {}, \"sha512-Wu1VHeILBK8KAWJUAiSZQX94GmOE45Rg6/538fKwiloUu21KncEkYGPqob2oSZ5mUT73vLGrHQjKw3KMPwfDzg==\"],\n\n    \"is-odd\": [\"is-odd@3.0.1\", \"\", { \"dependencies\": { \"is-number\": \"^6.0.0\" } }, \"sha512-CQpnWPrDwmP1+SMHXZhtLtJv90yiyVfluGsX5iNCVkrhQtU3TQHsUWPG9wkdk9Lgd5yNpAg9jQEo90CBaXgWMA==\"],\n\n    \"ms\": [\"ms@2.1.3\", \"\", {}, \"sha512-6FlzubTLZG3J2a/NVCAleEhjzq5oxgHyaCU9yYXvcLsvoVaHJq/s5xXI6/XXP6tz7R9xAOtHnSO/tXtF3WRTlA==\"],\n  }\n}\n")
      , ("package.json", "{\"name\":\"root\",\"workspaces\":[\"packages\\\\a?\"],\"dependencies\":{\"ms\":\"2.1.3\"}}")
      , ("packages/ab/package.json", "{\"name\":\"ab\",\"version\":\"1.0.0\",\"dependencies\":{\"is-odd\":\"3.0.1\"}}")
      ]
      [(BunProjectType, ".")]
  , BunLayout
      "links a path entry with a .. segment, \"packages\\\\..\\\\a\""
      [ ("a/package.json", "{\"name\":\"a\",\"version\":\"1.0.0\",\"dependencies\":{\"is-odd\":\"3.0.1\"}}")
      , ("bun.lock", "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"root\",\n      \"dependencies\": {\n        \"ms\": \"2.1.3\",\n      },\n    },\n    \"a\": {\n      \"name\": \"a\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-odd\": \"3.0.1\",\n      },\n    },\n  },\n  \"packages\": {\n    \"a\": [\"a@workspace:a\"],\n\n    \"is-number\": [\"is-number@6.0.0\", \"\", {}, \"sha512-Wu1VHeILBK8KAWJUAiSZQX94GmOE45Rg6/538fKwiloUu21KncEkYGPqob2oSZ5mUT73vLGrHQjKw3KMPwfDzg==\"],\n\n    \"is-odd\": [\"is-odd@3.0.1\", \"\", { \"dependencies\": { \"is-number\": \"^6.0.0\" } }, \"sha512-CQpnWPrDwmP1+SMHXZhtLtJv90yiyVfluGsX5iNCVkrhQtU3TQHsUWPG9wkdk9Lgd5yNpAg9jQEo90CBaXgWMA==\"],\n\n    \"ms\": [\"ms@2.1.3\", \"\", {}, \"sha512-6FlzubTLZG3J2a/NVCAleEhjzq5oxgHyaCU9yYXvcLsvoVaHJq/s5xXI6/XXP6tz7R9xAOtHnSO/tXtF3WRTlA==\"],\n  }\n}\n")
      , ("package.json", "{\"name\":\"root\",\"workspaces\":[\"packages\\\\..\\\\a\"],\"dependencies\":{\"ms\":\"2.1.3\"}}")
      , ("packages/z/package.json", "{\"name\":\"z\",\"version\":\"1.0.0\"}")
      ]
      [(BunProjectType, "."), (NpmProjectType, "packages/z/")]
  , BunLayout
      "links members of a glob with a .. segment, \"tools\\\\..\\\\pkgs\\\\*\""
      [ ("bun.lock", "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"root\",\n      \"dependencies\": {\n        \"ms\": \"2.1.3\",\n      },\n    },\n    \"pkgs/a\": {\n      \"name\": \"a\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-odd\": \"3.0.1\",\n      },\n    },\n  },\n  \"packages\": {\n    \"a\": [\"a@workspace:pkgs/a\"],\n\n    \"is-number\": [\"is-number@6.0.0\", \"\", {}, \"sha512-Wu1VHeILBK8KAWJUAiSZQX94GmOE45Rg6/538fKwiloUu21KncEkYGPqob2oSZ5mUT73vLGrHQjKw3KMPwfDzg==\"],\n\n    \"is-odd\": [\"is-odd@3.0.1\", \"\", { \"dependencies\": { \"is-number\": \"^6.0.0\" } }, \"sha512-CQpnWPrDwmP1+SMHXZhtLtJv90yiyVfluGsX5iNCVkrhQtU3TQHsUWPG9wkdk9Lgd5yNpAg9jQEo90CBaXgWMA==\"],\n\n    \"ms\": [\"ms@2.1.3\", \"\", {}, \"sha512-6FlzubTLZG3J2a/NVCAleEhjzq5oxgHyaCU9yYXvcLsvoVaHJq/s5xXI6/XXP6tz7R9xAOtHnSO/tXtF3WRTlA==\"],\n  }\n}\n")
      , ("package.json", "{\"name\":\"root\",\"workspaces\":[\"tools\\\\..\\\\pkgs\\\\*\"],\"dependencies\":{\"ms\":\"2.1.3\"}}")
      , ("pkgs/a/package.json", "{\"name\":\"a\",\"version\":\"1.0.0\",\"dependencies\":{\"is-odd\":\"3.0.1\"}}")
      ]
      [(BunProjectType, ".")]
  , BunLayout
      "folds packages/b, which \"!packages\\\\b\" excludes in Bun, as \"packages/*\" does"
      [ ("bun.lock", "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"root\",\n      \"dependencies\": {\n        \"ms\": \"2.1.3\",\n      },\n    },\n    \"packages/a\": {\n      \"name\": \"a\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-odd\": \"3.0.1\",\n      },\n    },\n  },\n  \"packages\": {\n    \"a\": [\"a@workspace:packages/a\"],\n\n    \"is-number\": [\"is-number@6.0.0\", \"\", {}, \"sha512-Wu1VHeILBK8KAWJUAiSZQX94GmOE45Rg6/538fKwiloUu21KncEkYGPqob2oSZ5mUT73vLGrHQjKw3KMPwfDzg==\"],\n\n    \"is-odd\": [\"is-odd@3.0.1\", \"\", { \"dependencies\": { \"is-number\": \"^6.0.0\" } }, \"sha512-CQpnWPrDwmP1+SMHXZhtLtJv90yiyVfluGsX5iNCVkrhQtU3TQHsUWPG9wkdk9Lgd5yNpAg9jQEo90CBaXgWMA==\"],\n\n    \"ms\": [\"ms@2.1.3\", \"\", {}, \"sha512-6FlzubTLZG3J2a/NVCAleEhjzq5oxgHyaCU9yYXvcLsvoVaHJq/s5xXI6/XXP6tz7R9xAOtHnSO/tXtF3WRTlA==\"],\n  }\n}\n")
      , ("package.json", "{\"name\":\"root\",\"workspaces\":[\"packages\\\\*\",\"!packages\\\\b\"],\"dependencies\":{\"ms\":\"2.1.3\"}}")
      , ("packages/a/package.json", "{\"name\":\"a\",\"version\":\"1.0.0\",\"dependencies\":{\"is-odd\":\"3.0.1\"}}")
      , ("packages/b/package.json", "{\"name\":\"b\",\"version\":\"1.0.0\",\"dependencies\":{\"is-number\":\"7.0.0\"}}")
      ]
      [(BunProjectType, ".")]
  , BunLayout
      "folds a matched package.json without a name, which Bun skips, as \"packages/*\" does"
      [ ("bun.lock", "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"root\",\n      \"dependencies\": {\n        \"ms\": \"2.1.3\",\n      },\n    },\n    \"packages/a\": {\n      \"name\": \"a\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-odd\": \"3.0.1\",\n      },\n    },\n  },\n  \"packages\": {\n    \"a\": [\"a@workspace:packages/a\"],\n\n    \"is-number\": [\"is-number@6.0.0\", \"\", {}, \"sha512-Wu1VHeILBK8KAWJUAiSZQX94GmOE45Rg6/538fKwiloUu21KncEkYGPqob2oSZ5mUT73vLGrHQjKw3KMPwfDzg==\"],\n\n    \"is-odd\": [\"is-odd@3.0.1\", \"\", { \"dependencies\": { \"is-number\": \"^6.0.0\" } }, \"sha512-CQpnWPrDwmP1+SMHXZhtLtJv90yiyVfluGsX5iNCVkrhQtU3TQHsUWPG9wkdk9Lgd5yNpAg9jQEo90CBaXgWMA==\"],\n\n    \"ms\": [\"ms@2.1.3\", \"\", {}, \"sha512-6FlzubTLZG3J2a/NVCAleEhjzq5oxgHyaCU9yYXvcLsvoVaHJq/s5xXI6/XXP6tz7R9xAOtHnSO/tXtF3WRTlA==\"],\n  }\n}\n")
      , ("package.json", "{\"name\":\"root\",\"workspaces\":[\"packages\\\\*\"],\"dependencies\":{\"ms\":\"2.1.3\"}}")
      , ("packages/a/package.json", "{\"name\":\"a\",\"version\":\"1.0.0\",\"dependencies\":{\"is-odd\":\"3.0.1\"}}")
      , ("packages/fixture/package.json", "{\"version\":\"1.0.0\",\"dependencies\":{\"is-number\":\"7.0.0\"}}")
      ]
      [(BunProjectType, ".")]
  , BunLayout
      "folds a dot directory, which Bun's * does not match, as \"packages/*\" does"
      [ ("bun.lock", "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"root\",\n      \"dependencies\": {\n        \"ms\": \"2.1.3\",\n      },\n    },\n    \"packages/a\": {\n      \"name\": \"a\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-odd\": \"3.0.1\",\n      },\n    },\n  },\n  \"packages\": {\n    \"a\": [\"a@workspace:packages/a\"],\n\n    \"is-number\": [\"is-number@6.0.0\", \"\", {}, \"sha512-Wu1VHeILBK8KAWJUAiSZQX94GmOE45Rg6/538fKwiloUu21KncEkYGPqob2oSZ5mUT73vLGrHQjKw3KMPwfDzg==\"],\n\n    \"is-odd\": [\"is-odd@3.0.1\", \"\", { \"dependencies\": { \"is-number\": \"^6.0.0\" } }, \"sha512-CQpnWPrDwmP1+SMHXZhtLtJv90yiyVfluGsX5iNCVkrhQtU3TQHsUWPG9wkdk9Lgd5yNpAg9jQEo90CBaXgWMA==\"],\n\n    \"ms\": [\"ms@2.1.3\", \"\", {}, \"sha512-6FlzubTLZG3J2a/NVCAleEhjzq5oxgHyaCU9yYXvcLsvoVaHJq/s5xXI6/XXP6tz7R9xAOtHnSO/tXtF3WRTlA==\"],\n  }\n}\n")
      , ("package.json", "{\"name\":\"root\",\"workspaces\":[\"packages\\\\*\"],\"dependencies\":{\"ms\":\"2.1.3\"}}")
      , ("packages/.tmpl/package.json", "{\"name\":\"tmpl\",\"version\":\"1.0.0\",\"dependencies\":{\"is-number\":\"7.0.0\"}}")
      , ("packages/a/package.json", "{\"name\":\"a\",\"version\":\"1.0.0\",\"dependencies\":{\"is-odd\":\"3.0.1\"}}")
      ]
      [(BunProjectType, ".")]
  , BunLayout
      "folds a CMakeFiles directory, which Bun's walk skips, as \"build/*\" does"
      [ ("build/CMakeFiles/package.json", "{\"name\":\"cm\",\"version\":\"1.0.0\",\"dependencies\":{\"is-number\":\"7.0.0\"}}")
      , ("build/a/package.json", "{\"name\":\"a\",\"version\":\"1.0.0\",\"dependencies\":{\"is-odd\":\"3.0.1\"}}")
      , ("bun.lock", "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"root\",\n      \"dependencies\": {\n        \"ms\": \"2.1.3\",\n      },\n    },\n    \"build/a\": {\n      \"name\": \"a\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-odd\": \"3.0.1\",\n      },\n    },\n  },\n  \"packages\": {\n    \"a\": [\"a@workspace:build/a\"],\n\n    \"is-number\": [\"is-number@6.0.0\", \"\", {}, \"sha512-Wu1VHeILBK8KAWJUAiSZQX94GmOE45Rg6/538fKwiloUu21KncEkYGPqob2oSZ5mUT73vLGrHQjKw3KMPwfDzg==\"],\n\n    \"is-odd\": [\"is-odd@3.0.1\", \"\", { \"dependencies\": { \"is-number\": \"^6.0.0\" } }, \"sha512-CQpnWPrDwmP1+SMHXZhtLtJv90yiyVfluGsX5iNCVkrhQtU3TQHsUWPG9wkdk9Lgd5yNpAg9jQEo90CBaXgWMA==\"],\n\n    \"ms\": [\"ms@2.1.3\", \"\", {}, \"sha512-6FlzubTLZG3J2a/NVCAleEhjzq5oxgHyaCU9yYXvcLsvoVaHJq/s5xXI6/XXP6tz7R9xAOtHnSO/tXtF3WRTlA==\"],\n  }\n}\n")
      , ("package.json", "{\"name\":\"root\",\"workspaces\":[\"build\\\\*\"],\"dependencies\":{\"ms\":\"2.1.3\"}}")
      ]
      [(BunProjectType, ".")]
  , BunLayout
      "links members of \"packages\\\\+(a|b)\""
      [ ("project/bun.lock", "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"root\",\n      \"dependencies\": {\n        \"ms\": \"2.1.3\",\n      },\n    },\n    \"packages/a\": {\n      \"name\": \"a\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-odd\": \"3.0.1\",\n      },\n    },\n    \"packages/b\": {\n      \"name\": \"b\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-number\": \"7.0.0\",\n      },\n    },\n  },\n  \"packages\": {\n    \"a\": [\"a@workspace:packages/a\"],\n\n    \"b\": [\"b@workspace:packages/b\"],\n\n    \"is-number\": [\"is-number@7.0.0\", \"\", {}, \"sha512-41Cifkg6e8TylSpdtTpeLVMqvSBEVzTttHvERD741+pnZ8ANv0004MRL43QKPDlK9cGvNp6NZWZUBlbGXYxxng==\"],\n\n    \"is-odd\": [\"is-odd@3.0.1\", \"\", { \"dependencies\": { \"is-number\": \"^6.0.0\" } }, \"sha512-CQpnWPrDwmP1+SMHXZhtLtJv90yiyVfluGsX5iNCVkrhQtU3TQHsUWPG9wkdk9Lgd5yNpAg9jQEo90CBaXgWMA==\"],\n\n    \"ms\": [\"ms@2.1.3\", \"\", {}, \"sha512-6FlzubTLZG3J2a/NVCAleEhjzq5oxgHyaCU9yYXvcLsvoVaHJq/s5xXI6/XXP6tz7R9xAOtHnSO/tXtF3WRTlA==\"],\n\n    \"is-odd/is-number\": [\"is-number@6.0.0\", \"\", {}, \"sha512-Wu1VHeILBK8KAWJUAiSZQX94GmOE45Rg6/538fKwiloUu21KncEkYGPqob2oSZ5mUT73vLGrHQjKw3KMPwfDzg==\"],\n  }\n}\n")
      , ("project/package.json", "{\"name\": \"root\", \"workspaces\": [\"packages\\\\+(a|b)\"], \"dependencies\": {\"ms\": \"2.1.3\"}}")
      , ("project/packages/a/package.json", "{\"name\": \"a\", \"version\": \"1.0.0\", \"dependencies\": {\"is-odd\": \"3.0.1\"}}")
      , ("project/packages/b/package.json", "{\"name\": \"b\", \"version\": \"1.0.0\", \"dependencies\": {\"is-number\": \"7.0.0\"}}")
      ]
      [(BunProjectType, "project/")]
  , BunLayout
      "links members of \"pkgs\\\\a[bc]\""
      [ ("project/bun.lock", "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"root\",\n      \"dependencies\": {\n        \"ms\": \"2.1.3\",\n      },\n    },\n    \"pkgs/ab\": {\n      \"name\": \"ab\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-odd\": \"3.0.1\",\n      },\n    },\n    \"pkgs/ac\": {\n      \"name\": \"ac\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-number\": \"7.0.0\",\n      },\n    },\n  },\n  \"packages\": {\n    \"ab\": [\"ab@workspace:pkgs/ab\"],\n\n    \"ac\": [\"ac@workspace:pkgs/ac\"],\n\n    \"is-number\": [\"is-number@7.0.0\", \"\", {}, \"sha512-41Cifkg6e8TylSpdtTpeLVMqvSBEVzTttHvERD741+pnZ8ANv0004MRL43QKPDlK9cGvNp6NZWZUBlbGXYxxng==\"],\n\n    \"is-odd\": [\"is-odd@3.0.1\", \"\", { \"dependencies\": { \"is-number\": \"^6.0.0\" } }, \"sha512-CQpnWPrDwmP1+SMHXZhtLtJv90yiyVfluGsX5iNCVkrhQtU3TQHsUWPG9wkdk9Lgd5yNpAg9jQEo90CBaXgWMA==\"],\n\n    \"ms\": [\"ms@2.1.3\", \"\", {}, \"sha512-6FlzubTLZG3J2a/NVCAleEhjzq5oxgHyaCU9yYXvcLsvoVaHJq/s5xXI6/XXP6tz7R9xAOtHnSO/tXtF3WRTlA==\"],\n\n    \"is-odd/is-number\": [\"is-number@6.0.0\", \"\", {}, \"sha512-Wu1VHeILBK8KAWJUAiSZQX94GmOE45Rg6/538fKwiloUu21KncEkYGPqob2oSZ5mUT73vLGrHQjKw3KMPwfDzg==\"],\n  }\n}\n")
      , ("project/package.json", "{\"name\": \"root\", \"workspaces\": [\"pkgs\\\\a[bc]\"], \"dependencies\": {\"ms\": \"2.1.3\"}}")
      , ("project/pkgs/ab/package.json", "{\"name\": \"ab\", \"version\": \"1.0.0\", \"dependencies\": {\"is-odd\": \"3.0.1\"}}")
      , ("project/pkgs/ac/package.json", "{\"name\": \"ac\", \"version\": \"1.0.0\", \"dependencies\": {\"is-number\": \"7.0.0\"}}")
      ]
      [(BunProjectType, "project/")]
  , BunLayout
      "links members of \"pkgs\\\\x{a,b}\""
      [ ("project/bun.lock", "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"root\",\n      \"dependencies\": {\n        \"ms\": \"2.1.3\",\n      },\n    },\n    \"pkgs/xa\": {\n      \"name\": \"xa\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-odd\": \"3.0.1\",\n      },\n    },\n    \"pkgs/xb\": {\n      \"name\": \"xb\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-number\": \"7.0.0\",\n      },\n    },\n  },\n  \"packages\": {\n    \"is-number\": [\"is-number@7.0.0\", \"\", {}, \"sha512-41Cifkg6e8TylSpdtTpeLVMqvSBEVzTttHvERD741+pnZ8ANv0004MRL43QKPDlK9cGvNp6NZWZUBlbGXYxxng==\"],\n\n    \"is-odd\": [\"is-odd@3.0.1\", \"\", { \"dependencies\": { \"is-number\": \"^6.0.0\" } }, \"sha512-CQpnWPrDwmP1+SMHXZhtLtJv90yiyVfluGsX5iNCVkrhQtU3TQHsUWPG9wkdk9Lgd5yNpAg9jQEo90CBaXgWMA==\"],\n\n    \"ms\": [\"ms@2.1.3\", \"\", {}, \"sha512-6FlzubTLZG3J2a/NVCAleEhjzq5oxgHyaCU9yYXvcLsvoVaHJq/s5xXI6/XXP6tz7R9xAOtHnSO/tXtF3WRTlA==\"],\n\n    \"xa\": [\"xa@workspace:pkgs/xa\"],\n\n    \"xb\": [\"xb@workspace:pkgs/xb\"],\n\n    \"is-odd/is-number\": [\"is-number@6.0.0\", \"\", {}, \"sha512-Wu1VHeILBK8KAWJUAiSZQX94GmOE45Rg6/538fKwiloUu21KncEkYGPqob2oSZ5mUT73vLGrHQjKw3KMPwfDzg==\"],\n  }\n}\n")
      , ("project/package.json", "{\"name\": \"root\", \"workspaces\": [\"pkgs\\\\x{a,b}\"], \"dependencies\": {\"ms\": \"2.1.3\"}}")
      , ("project/pkgs/xa/package.json", "{\"name\": \"xa\", \"version\": \"1.0.0\", \"dependencies\": {\"is-odd\": \"3.0.1\"}}")
      , ("project/pkgs/xb/package.json", "{\"name\": \"xb\", \"version\": \"1.0.0\", \"dependencies\": {\"is-number\": \"7.0.0\"}}")
      ]
      [(BunProjectType, "project/")]
  , BunLayout
      "links packages/b, which \"!packages\\\\b\" does not exclude from \"..\\\\project\\\\packages\\\\*\""
      [ ("project/bun.lock", "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"root\",\n      \"dependencies\": {\n        \"ms\": \"2.1.3\",\n      },\n    },\n    \"packages/a\": {\n      \"name\": \"a\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-odd\": \"3.0.1\",\n      },\n    },\n    \"packages/b\": {\n      \"name\": \"b\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-number\": \"7.0.0\",\n      },\n    },\n  },\n  \"packages\": {\n    \"a\": [\"a@workspace:packages/a\"],\n\n    \"b\": [\"b@workspace:packages/b\"],\n\n    \"is-number\": [\"is-number@7.0.0\", \"\", {}, \"sha512-41Cifkg6e8TylSpdtTpeLVMqvSBEVzTttHvERD741+pnZ8ANv0004MRL43QKPDlK9cGvNp6NZWZUBlbGXYxxng==\"],\n\n    \"is-odd\": [\"is-odd@3.0.1\", \"\", { \"dependencies\": { \"is-number\": \"^6.0.0\" } }, \"sha512-CQpnWPrDwmP1+SMHXZhtLtJv90yiyVfluGsX5iNCVkrhQtU3TQHsUWPG9wkdk9Lgd5yNpAg9jQEo90CBaXgWMA==\"],\n\n    \"ms\": [\"ms@2.1.3\", \"\", {}, \"sha512-6FlzubTLZG3J2a/NVCAleEhjzq5oxgHyaCU9yYXvcLsvoVaHJq/s5xXI6/XXP6tz7R9xAOtHnSO/tXtF3WRTlA==\"],\n\n    \"is-odd/is-number\": [\"is-number@6.0.0\", \"\", {}, \"sha512-Wu1VHeILBK8KAWJUAiSZQX94GmOE45Rg6/538fKwiloUu21KncEkYGPqob2oSZ5mUT73vLGrHQjKw3KMPwfDzg==\"],\n  }\n}\n")
      , ("project/package.json", "{\"name\": \"root\", \"workspaces\": [\"..\\\\project\\\\packages\\\\*\", \"!packages\\\\b\"], \"dependencies\": {\"ms\": \"2.1.3\"}}")
      , ("project/packages/a/package.json", "{\"name\": \"a\", \"version\": \"1.0.0\", \"dependencies\": {\"is-odd\": \"3.0.1\"}}")
      , ("project/packages/b/package.json", "{\"name\": \"b\", \"version\": \"1.0.0\", \"dependencies\": {\"is-number\": \"7.0.0\"}}")
      ]
      [(BunProjectType, "project/")]
  , BunLayout
      "links a member outside the root, \"..\\\\shared\""
      [ ("project/bun.lock", "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"root\",\n      \"dependencies\": {\n        \"ms\": \"2.1.3\",\n      },\n    },\n    \"../shared\": {\n      \"name\": \"shared\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-odd\": \"3.0.1\",\n      },\n    },\n  },\n  \"packages\": {\n    \"is-number\": [\"is-number@6.0.0\", \"\", {}, \"sha512-Wu1VHeILBK8KAWJUAiSZQX94GmOE45Rg6/538fKwiloUu21KncEkYGPqob2oSZ5mUT73vLGrHQjKw3KMPwfDzg==\"],\n\n    \"is-odd\": [\"is-odd@3.0.1\", \"\", { \"dependencies\": { \"is-number\": \"^6.0.0\" } }, \"sha512-CQpnWPrDwmP1+SMHXZhtLtJv90yiyVfluGsX5iNCVkrhQtU3TQHsUWPG9wkdk9Lgd5yNpAg9jQEo90CBaXgWMA==\"],\n\n    \"ms\": [\"ms@2.1.3\", \"\", {}, \"sha512-6FlzubTLZG3J2a/NVCAleEhjzq5oxgHyaCU9yYXvcLsvoVaHJq/s5xXI6/XXP6tz7R9xAOtHnSO/tXtF3WRTlA==\"],\n\n    \"shared\": [\"shared@workspace:../shared\"],\n  }\n}\n")
      , ("project/package.json", "{\"name\": \"root\", \"workspaces\": [\"..\\\\shared\"], \"dependencies\": {\"ms\": \"2.1.3\"}}")
      , ("shared/package.json", "{\"name\": \"shared\", \"version\": \"1.0.0\", \"dependencies\": {\"is-odd\": \"3.0.1\"}}")
      ]
      [(BunProjectType, "project/")]
  , BunLayout
      "folds packages/b, which \"!packages/b\" excludes from \"packages\\\\*\" in Bun, as \"packages/*\" does"
      [ ("project/bun.lock", "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"root\",\n      \"dependencies\": {\n        \"ms\": \"2.1.3\",\n      },\n    },\n    \"packages/a\": {\n      \"name\": \"a\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-odd\": \"3.0.1\",\n      },\n    },\n  },\n  \"packages\": {\n    \"a\": [\"a@workspace:packages/a\"],\n\n    \"is-number\": [\"is-number@6.0.0\", \"\", {}, \"sha512-Wu1VHeILBK8KAWJUAiSZQX94GmOE45Rg6/538fKwiloUu21KncEkYGPqob2oSZ5mUT73vLGrHQjKw3KMPwfDzg==\"],\n\n    \"is-odd\": [\"is-odd@3.0.1\", \"\", { \"dependencies\": { \"is-number\": \"^6.0.0\" } }, \"sha512-CQpnWPrDwmP1+SMHXZhtLtJv90yiyVfluGsX5iNCVkrhQtU3TQHsUWPG9wkdk9Lgd5yNpAg9jQEo90CBaXgWMA==\"],\n\n    \"ms\": [\"ms@2.1.3\", \"\", {}, \"sha512-6FlzubTLZG3J2a/NVCAleEhjzq5oxgHyaCU9yYXvcLsvoVaHJq/s5xXI6/XXP6tz7R9xAOtHnSO/tXtF3WRTlA==\"],\n  }\n}\n")
      , ("project/package.json", "{\"name\": \"root\", \"workspaces\": [\"packages\\\\*\", \"!packages/b\"], \"dependencies\": {\"ms\": \"2.1.3\"}}")
      , ("project/packages/a/package.json", "{\"name\": \"a\", \"version\": \"1.0.0\", \"dependencies\": {\"is-odd\": \"3.0.1\"}}")
      , ("project/packages/b/package.json", "{\"name\": \"b\", \"version\": \"1.0.0\", \"dependencies\": {\"is-number\": \"7.0.0\"}}")
      ]
      [(BunProjectType, "project/")]
  , BunLayout
      "folds a nameless member of \"packages/*\" into the project, as for any entry without a backslash"
      [ ("project/bun.lock", "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"root\",\n      \"dependencies\": {\n        \"ms\": \"2.1.3\",\n      },\n    },\n    \"packages/a\": {\n      \"name\": \"a\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-odd\": \"3.0.1\",\n      },\n    },\n  },\n  \"packages\": {\n    \"a\": [\"a@workspace:packages/a\"],\n\n    \"is-number\": [\"is-number@6.0.0\", \"\", {}, \"sha512-Wu1VHeILBK8KAWJUAiSZQX94GmOE45Rg6/538fKwiloUu21KncEkYGPqob2oSZ5mUT73vLGrHQjKw3KMPwfDzg==\"],\n\n    \"is-odd\": [\"is-odd@3.0.1\", \"\", { \"dependencies\": { \"is-number\": \"^6.0.0\" } }, \"sha512-CQpnWPrDwmP1+SMHXZhtLtJv90yiyVfluGsX5iNCVkrhQtU3TQHsUWPG9wkdk9Lgd5yNpAg9jQEo90CBaXgWMA==\"],\n\n    \"ms\": [\"ms@2.1.3\", \"\", {}, \"sha512-6FlzubTLZG3J2a/NVCAleEhjzq5oxgHyaCU9yYXvcLsvoVaHJq/s5xXI6/XXP6tz7R9xAOtHnSO/tXtF3WRTlA==\"],\n  }\n}\n")
      , ("project/package.json", "{\"name\": \"root\", \"workspaces\": [\"packages/*\"], \"dependencies\": {\"ms\": \"2.1.3\"}}")
      , ("project/packages/a/package.json", "{\"name\": \"a\", \"version\": \"1.0.0\", \"dependencies\": {\"is-odd\": \"3.0.1\"}}")
      , ("project/packages/fixture/package.json", "{\"version\": \"1.0.0\", \"dependencies\": {\"is-number\": \"7.0.0\"}}")
      ]
      [(BunProjectType, "project/")]
  , BunLayout
      "folds packages/.tmpl under \"packages/*\" into the project, as for any entry without a backslash"
      [ ("project/bun.lock", "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"root\",\n      \"dependencies\": {\n        \"ms\": \"2.1.3\",\n      },\n    },\n    \"packages/a\": {\n      \"name\": \"a\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-odd\": \"3.0.1\",\n      },\n    },\n  },\n  \"packages\": {\n    \"a\": [\"a@workspace:packages/a\"],\n\n    \"is-number\": [\"is-number@6.0.0\", \"\", {}, \"sha512-Wu1VHeILBK8KAWJUAiSZQX94GmOE45Rg6/538fKwiloUu21KncEkYGPqob2oSZ5mUT73vLGrHQjKw3KMPwfDzg==\"],\n\n    \"is-odd\": [\"is-odd@3.0.1\", \"\", { \"dependencies\": { \"is-number\": \"^6.0.0\" } }, \"sha512-CQpnWPrDwmP1+SMHXZhtLtJv90yiyVfluGsX5iNCVkrhQtU3TQHsUWPG9wkdk9Lgd5yNpAg9jQEo90CBaXgWMA==\"],\n\n    \"ms\": [\"ms@2.1.3\", \"\", {}, \"sha512-6FlzubTLZG3J2a/NVCAleEhjzq5oxgHyaCU9yYXvcLsvoVaHJq/s5xXI6/XXP6tz7R9xAOtHnSO/tXtF3WRTlA==\"],\n  }\n}\n")
      , ("project/package.json", "{\"name\": \"root\", \"workspaces\": [\"packages/*\"], \"dependencies\": {\"ms\": \"2.1.3\"}}")
      , ("project/packages/.tmpl/package.json", "{\"name\": \"tmpl\", \"version\": \"1.0.0\", \"dependencies\": {\"is-number\": \"7.0.0\"}}")
      , ("project/packages/a/package.json", "{\"name\": \"a\", \"version\": \"1.0.0\", \"dependencies\": {\"is-odd\": \"3.0.1\"}}")
      ]
      [(BunProjectType, "project/")]
  , BunLayout
      "folds packages/b under \"!packages/b\" into the project, as for any entry without a backslash"
      [ ("project/bun.lock", "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"root\",\n      \"dependencies\": {\n        \"ms\": \"2.1.3\",\n      },\n    },\n    \"packages/a\": {\n      \"name\": \"a\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-odd\": \"3.0.1\",\n      },\n    },\n  },\n  \"packages\": {\n    \"a\": [\"a@workspace:packages/a\"],\n\n    \"is-number\": [\"is-number@6.0.0\", \"\", {}, \"sha512-Wu1VHeILBK8KAWJUAiSZQX94GmOE45Rg6/538fKwiloUu21KncEkYGPqob2oSZ5mUT73vLGrHQjKw3KMPwfDzg==\"],\n\n    \"is-odd\": [\"is-odd@3.0.1\", \"\", { \"dependencies\": { \"is-number\": \"^6.0.0\" } }, \"sha512-CQpnWPrDwmP1+SMHXZhtLtJv90yiyVfluGsX5iNCVkrhQtU3TQHsUWPG9wkdk9Lgd5yNpAg9jQEo90CBaXgWMA==\"],\n\n    \"ms\": [\"ms@2.1.3\", \"\", {}, \"sha512-6FlzubTLZG3J2a/NVCAleEhjzq5oxgHyaCU9yYXvcLsvoVaHJq/s5xXI6/XXP6tz7R9xAOtHnSO/tXtF3WRTlA==\"],\n  }\n}\n")
      , ("project/package.json", "{\"name\": \"root\", \"workspaces\": [\"packages/*\", \"!packages/b\"], \"dependencies\": {\"ms\": \"2.1.3\"}}")
      , ("project/packages/a/package.json", "{\"name\": \"a\", \"version\": \"1.0.0\", \"dependencies\": {\"is-odd\": \"3.0.1\"}}")
      , ("project/packages/b/package.json", "{\"name\": \"b\", \"version\": \"1.0.0\", \"dependencies\": {\"is-number\": \"7.0.0\"}}")
      ]
      [(BunProjectType, "project/")]
  , BunLayout
      "folds build/CMakeFiles under \"build/*\" into the project, as for any entry without a backslash"
      [ ("project/build/CMakeFiles/package.json", "{\"name\": \"cm\", \"version\": \"1.0.0\", \"dependencies\": {\"is-number\": \"7.0.0\"}}")
      , ("project/build/a/package.json", "{\"name\": \"a\", \"version\": \"1.0.0\", \"dependencies\": {\"is-odd\": \"3.0.1\"}}")
      , ("project/bun.lock", "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"root\",\n      \"dependencies\": {\n        \"ms\": \"2.1.3\",\n      },\n    },\n    \"build/a\": {\n      \"name\": \"a\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-odd\": \"3.0.1\",\n      },\n    },\n  },\n  \"packages\": {\n    \"a\": [\"a@workspace:build/a\"],\n\n    \"is-number\": [\"is-number@6.0.0\", \"\", {}, \"sha512-Wu1VHeILBK8KAWJUAiSZQX94GmOE45Rg6/538fKwiloUu21KncEkYGPqob2oSZ5mUT73vLGrHQjKw3KMPwfDzg==\"],\n\n    \"is-odd\": [\"is-odd@3.0.1\", \"\", { \"dependencies\": { \"is-number\": \"^6.0.0\" } }, \"sha512-CQpnWPrDwmP1+SMHXZhtLtJv90yiyVfluGsX5iNCVkrhQtU3TQHsUWPG9wkdk9Lgd5yNpAg9jQEo90CBaXgWMA==\"],\n\n    \"ms\": [\"ms@2.1.3\", \"\", {}, \"sha512-6FlzubTLZG3J2a/NVCAleEhjzq5oxgHyaCU9yYXvcLsvoVaHJq/s5xXI6/XXP6tz7R9xAOtHnSO/tXtF3WRTlA==\"],\n  }\n}\n")
      , ("project/package.json", "{\"name\": \"root\", \"workspaces\": [\"build/*\"], \"dependencies\": {\"ms\": \"2.1.3\"}}")
      ]
      [(BunProjectType, "project/")]
  , BunLayout
      "folds packages/b under \"packages/*\" into the project, though \"!packages\\\\b\" excludes it in Bun"
      [ ("project/bun.lock", "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"root\",\n      \"dependencies\": {\n        \"ms\": \"2.1.3\",\n      },\n    },\n    \"packages/a\": {\n      \"name\": \"a\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-odd\": \"3.0.1\",\n      },\n    },\n  },\n  \"packages\": {\n    \"a\": [\"a@workspace:packages/a\"],\n\n    \"is-number\": [\"is-number@6.0.0\", \"\", {}, \"sha512-Wu1VHeILBK8KAWJUAiSZQX94GmOE45Rg6/538fKwiloUu21KncEkYGPqob2oSZ5mUT73vLGrHQjKw3KMPwfDzg==\"],\n\n    \"is-odd\": [\"is-odd@3.0.1\", \"\", { \"dependencies\": { \"is-number\": \"^6.0.0\" } }, \"sha512-CQpnWPrDwmP1+SMHXZhtLtJv90yiyVfluGsX5iNCVkrhQtU3TQHsUWPG9wkdk9Lgd5yNpAg9jQEo90CBaXgWMA==\"],\n\n    \"ms\": [\"ms@2.1.3\", \"\", {}, \"sha512-6FlzubTLZG3J2a/NVCAleEhjzq5oxgHyaCU9yYXvcLsvoVaHJq/s5xXI6/XXP6tz7R9xAOtHnSO/tXtF3WRTlA==\"],\n  }\n}\n")
      , ("project/package.json", "{\"name\": \"root\", \"workspaces\": [\"packages/*\", \"!packages\\\\b\"], \"dependencies\": {\"ms\": \"2.1.3\"}}")
      , ("project/packages/a/package.json", "{\"name\": \"a\", \"version\": \"1.0.0\", \"dependencies\": {\"is-odd\": \"3.0.1\"}}")
      , ("project/packages/b/package.json", "{\"name\": \"b\", \"version\": \"1.0.0\", \"dependencies\": {\"is-number\": \"7.0.0\"}}")
      ]
      [(BunProjectType, "project/")]
  , BunLayout
      "links app and libbin, which \"!lib\\\\bin\" does not exclude from \".\\\\*\" in Bun"
      [ ("app/package.json", "{\"name\": \"a\", \"version\": \"1.0.0\", \"dependencies\": {\"is-odd\": \"3.0.1\"}}")
      , ("bun.lock", "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"root\",\n      \"dependencies\": {\n        \"ms\": \"2.1.3\",\n      },\n    },\n    \"app\": {\n      \"name\": \"a\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-odd\": \"3.0.1\",\n      },\n    },\n    \"libbin\": {\n      \"name\": \"libbin\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-number\": \"7.0.0\",\n      },\n    },\n  },\n  \"packages\": {\n    \"a\": [\"a@workspace:app\"],\n\n    \"is-number\": [\"is-number@7.0.0\", \"\", {}, \"sha512-41Cifkg6e8TylSpdtTpeLVMqvSBEVzTttHvERD741+pnZ8ANv0004MRL43QKPDlK9cGvNp6NZWZUBlbGXYxxng==\"],\n\n    \"is-odd\": [\"is-odd@3.0.1\", \"\", { \"dependencies\": { \"is-number\": \"^6.0.0\" } }, \"sha512-CQpnWPrDwmP1+SMHXZhtLtJv90yiyVfluGsX5iNCVkrhQtU3TQHsUWPG9wkdk9Lgd5yNpAg9jQEo90CBaXgWMA==\"],\n\n    \"libbin\": [\"libbin@workspace:libbin\"],\n\n    \"ms\": [\"ms@2.1.3\", \"\", {}, \"sha512-6FlzubTLZG3J2a/NVCAleEhjzq5oxgHyaCU9yYXvcLsvoVaHJq/s5xXI6/XXP6tz7R9xAOtHnSO/tXtF3WRTlA==\"],\n\n    \"is-odd/is-number\": [\"is-number@6.0.0\", \"\", {}, \"sha512-Wu1VHeILBK8KAWJUAiSZQX94GmOE45Rg6/538fKwiloUu21KncEkYGPqob2oSZ5mUT73vLGrHQjKw3KMPwfDzg==\"],\n  }\n}\n")
      , ("libbin/package.json", "{\"name\": \"libbin\", \"version\": \"1.0.0\", \"dependencies\": {\"is-number\": \"7.0.0\"}}")
      , ("package.json", "{\"name\": \"root\", \"workspaces\": [\".\\\\*\", \"!lib\\\\bin\"], \"dependencies\": {\"ms\": \"2.1.3\"}}")
      ]
      [(BunProjectType, ".")]
  , BunLayout
      "folds pkgs/a[bc], which \"pkgs\\\\a[bc]\" does not list, as \"pkgs/a[bc]\" does"
      [ ("bun.lock", "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"root\",\n      \"dependencies\": {\n        \"ms\": \"2.1.3\",\n      },\n    },\n    \"pkgs/ab\": {\n      \"name\": \"ab\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-odd\": \"3.0.1\",\n      },\n    },\n  },\n  \"packages\": {\n    \"ab\": [\"ab@workspace:pkgs/ab\"],\n\n    \"is-number\": [\"is-number@6.0.0\", \"\", {}, \"sha512-Wu1VHeILBK8KAWJUAiSZQX94GmOE45Rg6/538fKwiloUu21KncEkYGPqob2oSZ5mUT73vLGrHQjKw3KMPwfDzg==\"],\n\n    \"is-odd\": [\"is-odd@3.0.1\", \"\", { \"dependencies\": { \"is-number\": \"^6.0.0\" } }, \"sha512-CQpnWPrDwmP1+SMHXZhtLtJv90yiyVfluGsX5iNCVkrhQtU3TQHsUWPG9wkdk9Lgd5yNpAg9jQEo90CBaXgWMA==\"],\n\n    \"ms\": [\"ms@2.1.3\", \"\", {}, \"sha512-6FlzubTLZG3J2a/NVCAleEhjzq5oxgHyaCU9yYXvcLsvoVaHJq/s5xXI6/XXP6tz7R9xAOtHnSO/tXtF3WRTlA==\"],\n  }\n}\n")
      , ("package.json", "{\"name\": \"root\", \"workspaces\": [\"pkgs\\\\a[bc]\"], \"dependencies\": {\"ms\": \"2.1.3\"}}")
      , ("pkgs/a[bc]/package.json", "{\"name\": \"lit\", \"version\": \"1.0.0\", \"dependencies\": {\"is-number\": \"7.0.0\"}}")
      , ("pkgs/ab/package.json", "{\"name\": \"ab\", \"version\": \"1.0.0\", \"dependencies\": {\"is-odd\": \"3.0.1\"}}")
      ]
      [(BunProjectType, ".")]
  ]

-- | Layouts with a file name that Windows does not allow.
posixLayouts :: [BunLayout]
posixLayouts =
  [ BunLayout
      "links a member whose name has a literal * matched by \"apps/\\\\*x*\""
      [ ("apps/*x1/package.json", "{\"name\":\"x1\",\"version\":\"1.0.0\",\"dependencies\":{\"is-odd\":\"3.0.1\"}}")
      , ("bun.lock", "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"root\",\n      \"dependencies\": {\n        \"ms\": \"2.1.3\",\n      },\n    },\n    \"apps/*x1\": {\n      \"name\": \"x1\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-odd\": \"3.0.1\",\n      },\n    },\n  },\n  \"packages\": {\n    \"is-number\": [\"is-number@6.0.0\", \"\", {}, \"sha512-Wu1VHeILBK8KAWJUAiSZQX94GmOE45Rg6/538fKwiloUu21KncEkYGPqob2oSZ5mUT73vLGrHQjKw3KMPwfDzg==\"],\n\n    \"is-odd\": [\"is-odd@3.0.1\", \"\", { \"dependencies\": { \"is-number\": \"^6.0.0\" } }, \"sha512-CQpnWPrDwmP1+SMHXZhtLtJv90yiyVfluGsX5iNCVkrhQtU3TQHsUWPG9wkdk9Lgd5yNpAg9jQEo90CBaXgWMA==\"],\n\n    \"ms\": [\"ms@2.1.3\", \"\", {}, \"sha512-6FlzubTLZG3J2a/NVCAleEhjzq5oxgHyaCU9yYXvcLsvoVaHJq/s5xXI6/XXP6tz7R9xAOtHnSO/tXtF3WRTlA==\"],\n\n    \"x1\": [\"x1@workspace:apps/*x1\"],\n  }\n}\n")
      , ("package.json", "{\"name\":\"root\",\"workspaces\":[\"apps/\\\\*x*\"],\"dependencies\":{\"ms\":\"2.1.3\"}}")
      ]
      [(BunProjectType, ".")]
  , BunLayout
      "keeps apps/other as its own project for the path entry \"apps/\\\\*\", which is the directory apps/*"
      [ ("apps/*/package.json", "{\"name\":\"star\",\"version\":\"1.0.0\",\"dependencies\":{\"is-odd\":\"3.0.1\"}}")
      , ("apps/other/package.json", "{\"name\":\"other\",\"version\":\"1.0.0\",\"dependencies\":{\"is-number\":\"7.0.0\"}}")
      , ("bun.lock", "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"root\",\n      \"dependencies\": {\n        \"ms\": \"2.1.3\",\n      },\n    },\n    \"apps/*\": {\n      \"name\": \"star\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-odd\": \"3.0.1\",\n      },\n    },\n  },\n  \"packages\": {\n    \"is-number\": [\"is-number@6.0.0\", \"\", {}, \"sha512-Wu1VHeILBK8KAWJUAiSZQX94GmOE45Rg6/538fKwiloUu21KncEkYGPqob2oSZ5mUT73vLGrHQjKw3KMPwfDzg==\"],\n\n    \"is-odd\": [\"is-odd@3.0.1\", \"\", { \"dependencies\": { \"is-number\": \"^6.0.0\" } }, \"sha512-CQpnWPrDwmP1+SMHXZhtLtJv90yiyVfluGsX5iNCVkrhQtU3TQHsUWPG9wkdk9Lgd5yNpAg9jQEo90CBaXgWMA==\"],\n\n    \"ms\": [\"ms@2.1.3\", \"\", {}, \"sha512-6FlzubTLZG3J2a/NVCAleEhjzq5oxgHyaCU9yYXvcLsvoVaHJq/s5xXI6/XXP6tz7R9xAOtHnSO/tXtF3WRTlA==\"],\n\n    \"star\": [\"star@workspace:apps/*\"],\n  }\n}\n")
      , ("package.json", "{\"name\":\"root\",\"workspaces\":[\"apps/\\\\*\"],\"dependencies\":{\"ms\":\"2.1.3\"}}")
      ]
      [(BunProjectType, "."), (NpmProjectType, "apps/other/")]
  , BunLayout
      "folds packages\\extra, a directory name with a backslash that \"packages\\\\*\" does not list, as fossa did before"
      [ ("bun.lock", "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"root\",\n      \"dependencies\": {\n        \"ms\": \"2.1.3\",\n      },\n    },\n  },\n  \"packages\": {\n    \"ms\": [\"ms@2.1.3\", \"\", {}, \"sha512-6FlzubTLZG3J2a/NVCAleEhjzq5oxgHyaCU9yYXvcLsvoVaHJq/s5xXI6/XXP6tz7R9xAOtHnSO/tXtF3WRTlA==\"],\n  }\n}\n")
      , ("package.json", "{\"name\": \"root\", \"workspaces\": [\"packages\\\\*\"], \"dependencies\": {\"ms\": \"2.1.3\"}}")
      , ("packages\\extra/package.json", "{\"name\": \"b\", \"version\": \"1.0.0\", \"dependencies\": {\"is-number\": \"7.0.0\"}}")
      ]
      [(BunProjectType, ".")]
  , BunLayout
      "folds packages\\extra for \"packages\\\\*\" beside \"packages/*\""
      [ ("bun.lock", "{\n  \"lockfileVersion\": 2,\n  \"configVersion\": 1,\n  \"workspaces\": {\n    \"\": {\n      \"name\": \"root\",\n      \"dependencies\": {\n        \"ms\": \"2.1.3\",\n      },\n    },\n    \"packages/a\": {\n      \"name\": \"a\",\n      \"version\": \"1.0.0\",\n      \"dependencies\": {\n        \"is-odd\": \"3.0.1\",\n      },\n    },\n  },\n  \"packages\": {\n    \"a\": [\"a@workspace:packages/a\"],\n\n    \"is-number\": [\"is-number@6.0.0\", \"\", {}, \"sha512-Wu1VHeILBK8KAWJUAiSZQX94GmOE45Rg6/538fKwiloUu21KncEkYGPqob2oSZ5mUT73vLGrHQjKw3KMPwfDzg==\"],\n\n    \"is-odd\": [\"is-odd@3.0.1\", \"\", { \"dependencies\": { \"is-number\": \"^6.0.0\" } }, \"sha512-CQpnWPrDwmP1+SMHXZhtLtJv90yiyVfluGsX5iNCVkrhQtU3TQHsUWPG9wkdk9Lgd5yNpAg9jQEo90CBaXgWMA==\"],\n\n    \"ms\": [\"ms@2.1.3\", \"\", {}, \"sha512-6FlzubTLZG3J2a/NVCAleEhjzq5oxgHyaCU9yYXvcLsvoVaHJq/s5xXI6/XXP6tz7R9xAOtHnSO/tXtF3WRTlA==\"],\n  }\n}\n")
      , ("package.json", "{\"name\": \"root\", \"workspaces\": [\"packages/*\", \"packages\\\\*\"], \"dependencies\": {\"ms\": \"2.1.3\"}}")
      , ("packages/a/package.json", "{\"name\": \"a\", \"version\": \"1.0.0\", \"dependencies\": {\"is-odd\": \"3.0.1\"}}")
      , ("packages\\extra/package.json", "{\"name\": \"b\", \"version\": \"1.0.0\", \"dependencies\": {\"is-number\": \"7.0.0\"}}")
      ]
      [(BunProjectType, ".")]
  ]

spec :: Spec
spec = describe "Bun workspaces in discovery" $
  for_ (layouts <> if SysInfo.os == "mingw32" then [] else posixLayouts) $ \BunLayout{description, files, expected} ->
    itWithTempDir' description $ \dir -> do
      sendIO . for_ files $ \(rel, contents) -> do
        let path = toFilePath dir </> rel
        createDirectoryIfMissing True (takeDirectory path)
        TIO.writeFile path contents
      projects <- discover dir
      sort (map (describeProject dir) projects) `shouldBe'` sort (map (bimap show normalise) expected)

describeProject :: Path Abs Dir -> DiscoveredProject a -> (String, FilePath)
describeProject root project =
  ( show (projectType project)
  , maybe "." toFilePath (stripProperPrefix root (projectPath project))
  )
