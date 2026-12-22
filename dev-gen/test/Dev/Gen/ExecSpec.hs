module Dev.Gen.ExecSpec
  ( Result (..),
    readLines,
    readTOML,
    readVendorTargets,
    readGleamPackages,
    writeJSON,
    writeLines,
  )
where

import Data.Aeson qualified as Aeson
import Data.Vector (Vector)
import Dev.Gen.Command qualified as Command
import Dev.Gen.FileFormat qualified as FileFormat
import Dev.Gen.FilePath (FilePath)
import Relude.Base (Eq, Show, Type, Typeable)
import Relude.String (Text)
import Toml.FromValue qualified as Toml

type Result :: Type
data Result where
  Result ::
    (Typeable a, Eq a, Show a) =>
    Command.Command a ->
    a ->
    Result

deriving stock instance Show Result

writeJSON ::
  (Aeson.ToJSON a, Eq a, Show a, Typeable a) =>
  FilePath ->
  a ->
  Result
writeJSON = _result2' Command.WriteJSON

readLines :: FilePath -> Vector Text -> Result
readLines = _result1 Command.ReadLines

writeLines :: FilePath -> Vector Text -> Result
writeLines = _result2' Command.WriteLines

readTOML ::
  (Toml.FromValue a, Eq a, Show a, Typeable a) =>
  FilePath ->
  a ->
  Result
readTOML = _result1 Command.ReadTOML

readVendorTargets :: Vector (Text, Text) -> Result
readVendorTargets = _result0 Command.ReadVendorTargets

readGleamPackages :: Vector FileFormat.GleamPackage -> Result
readGleamPackages = _result0 Command.ReadGleamPackages

_result0 :: (Typeable a, Eq a, Show a) => Command.Command a -> a -> Result
_result0 = Result

_result1 ::
  (Typeable b, Eq b, Show b) =>
  (a -> Command.Command b) ->
  a ->
  b ->
  Result
_result1 command a = Result (command a)

_result2' :: (a -> b -> Command.Command ()) -> a -> b -> Result
_result2' command a b = Result (command a b) ()
