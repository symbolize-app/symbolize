module Dev.Gen.Command
  ( Command (..),
  )
where

import Data.Aeson qualified as Aeson
import Data.Typeable (cast)
import Data.Vector (Vector)
import Dev.Gen.FileFormat qualified as FileFormat
import Dev.Gen.FilePath (FilePath)
import Relude.Base (Eq ((==)), Show, Type, Typeable)
import Relude.Bool (Bool (False, True))
import Relude.Monad (maybe)
import Relude.String (Text)
import Toml.FromValue qualified as Toml

type Command :: Type -> Type
data Command a where
  WriteJSON ::
    (Aeson.ToJSON b, Eq b, Show b, Typeable b) =>
    FilePath ->
    b ->
    Command ()
  ReadTOML ::
    (Toml.FromValue a, Eq a, Show a, Typeable a) =>
    FilePath ->
    Command a
  ReadLines :: FilePath -> Command (Vector Text)
  WriteLines :: FilePath -> Vector Text -> Command ()
  ReadVendorTargets :: Command (Vector (Text, Text))
  ReadGleamPackages :: Command (Vector FileFormat.GleamPackage)

instance Eq (Command a) where
  (==) :: Command a -> Command a -> Bool
  (WriteJSON filePathX valueX) == (WriteJSON filePathY valueY) =
    maybe
      False
      ( \valueY' ->
          (filePathX, valueX)
            == (filePathY, valueY')
      )
      (cast valueY)
  (ReadLines filePathX) == (ReadLines filePathY) =
    filePathX == filePathY
  (WriteLines filePathX valueX) == (WriteLines filePathY valueY) =
    (filePathX, valueX) == (filePathY, valueY)
  (ReadTOML filePathX) == (ReadTOML filePathY) =
    filePathX == filePathY
  ReadVendorTargets == ReadVendorTargets = True
  ReadGleamPackages == ReadGleamPackages = True
  _ == _ = False

deriving stock instance Show (Command a)
