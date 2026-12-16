module Strategy.Cargo.Lock (
  CargoLock (..),
  CargoPackage (..),
  CargoDependency (..),
  CargoLockError (..),
  parseCargoLock,
  parseDependencyString,
) where

import Data.Maybe (fromMaybe)
import Data.String.Conversion (toText)
import Data.Text (Text)
import Data.Text qualified as Text
import Diag.Diagnostic (ToDiagnostic (..))
import Errata (Errata (..))
import Toml (Result (Failure, Success), decode)
import Toml.Schema qualified

-- | A parsed Cargo.lock file.
data CargoLock = CargoLock
  { lockVersion :: Int
  , lockWarnings :: [Text]
  , lockPackages :: [CargoPackage]
  }
  deriving (Eq, Show)

-- | A single [[package]] entry in a Cargo.lock file.
data CargoPackage = CargoPackage
  { packageName :: Text
  , packageVersion :: Maybe Text
  , packageSource :: Maybe Text
  , packageChecksum :: Maybe Text
  , packageDependencies :: [CargoDependency]
  }
  deriving (Eq, Show)

-- | A single entry of a [[package]] "dependencies" array.
data CargoDependency = CargoDependency
  { depName :: Text
  , depVersion :: Maybe Text
  }
  deriving (Eq, Show)

-- | Errors raised by 'parseCargoLock'.
data CargoLockError
  = -- | The input is not valid TOML (or does not fit the expected Cargo.lock structure).
    TomlParseError Text
  | -- | The lockfile version is missing or predates v3.
    UnsupportedVersion Int
  deriving (Eq, Show)

instance ToDiagnostic CargoLockError where
  renderDiagnostic (TomlParseError reason) = renderDiagnostic reason
  renderDiagnostic (UnsupportedVersion version) =
    Errata (Just ("unsupported Cargo.lock version " <> toText version)) [] Nothing

-- | Parse the contents of a Cargo.lock file.
parseCargoLock :: Text -> Either CargoLockError CargoLock
parseCargoLock contents =
  case decode contents of
    Failure errs -> Left $ TomlParseError $ Text.unlines (map toText errs)
    Success _ (RawLock mVersion rawPackages) ->
      checkVersion mVersion (map toPackage rawPackages)

checkVersion :: Maybe Int -> [CargoPackage] -> Either CargoLockError CargoLock
checkVersion mVersion packages
  | Nothing <- mVersion =
      Left (UnsupportedVersion 0)
  | Just version <- mVersion, version < 3 = Left (UnsupportedVersion version)
  | Just version <- mVersion =
      let warnings =
            if version > 4
              then
                [ "Cargo.lock version "
                    <> toText version
                    <> " is newer than the supported range (3-4); parsed on a best-effort basis."
                ]
              else []
       in Right (CargoLock version warnings packages)

-- | Split a "dependencies" entry into name and optional version, stripping a
-- trailing parenthesized source suffix first: "ansi_term" -> Nothing,
-- "ansi_term 0.12.1" -> Just "0.12.1".
parseDependencyString :: Text -> CargoDependency
parseDependencyString s =
  let plain = stripSourceSuffix s
      (prefix, version) = Text.breakOnEnd " " plain
   in if Text.null prefix
        then CargoDependency plain Nothing
        else CargoDependency (Text.stripEnd prefix) (Just version)

-- | Strip a trailing parenthesized source suffix from a "dependencies" entry;
-- an entry without a well-formed "(…)" group is returned unchanged.
stripSourceSuffix :: Text -> Text
stripSourceSuffix s =
  case Text.stripSuffix ")" s of
    Nothing -> s
    Just t ->
      let (beforeParen, _) = Text.breakOnEnd "(" t
          -- 'breakOnEnd' keeps the needle in its first component: drop the
          -- " (" that opens the source suffix.
          nameVer = fromMaybe beforeParen (Text.stripSuffix " (" beforeParen)
       in if Text.null nameVer then s else nameVer

-- | Pre-validation shape used by the TOML schema: the version is not yet
-- checked and dependency entries are still raw strings.
data RawLock = RawLock
  { rawVersion :: Maybe Int
  , rawPackages :: [RawPackage]
  }
  deriving (Eq, Show)

data RawPackage = RawPackage
  { rawPackageName :: Text
  , rawPackageVersion :: Maybe Text
  , rawPackageSource :: Maybe Text
  , rawPackageChecksum :: Maybe Text
  , rawPackageDepStrings :: Maybe [Text]
  }
  deriving (Eq, Show)

instance Toml.Schema.FromValue RawLock where
  fromValue =
    Toml.Schema.parseTableFromValue $
      RawLock
        <$> Toml.Schema.optKey "version"
        <*> Toml.Schema.reqKey "package"

instance Toml.Schema.FromValue RawPackage where
  fromValue =
    Toml.Schema.parseTableFromValue $
      RawPackage
        <$> Toml.Schema.reqKey "name"
        <*> Toml.Schema.optKey "version"
        <*> Toml.Schema.optKey "source"
        <*> Toml.Schema.optKey "checksum"
        <*> Toml.Schema.optKey "dependencies"

toPackage :: RawPackage -> CargoPackage
toPackage raw =
  CargoPackage
    { packageName = rawPackageName raw
    , packageVersion = rawPackageVersion raw
    , packageSource = rawPackageSource raw
    , packageChecksum = rawPackageChecksum raw
    , packageDependencies = maybe [] (map parseDependencyString) (rawPackageDepStrings raw)
    }
