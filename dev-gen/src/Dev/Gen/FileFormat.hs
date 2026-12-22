module Dev.Gen.FileFormat
  ( GleamPackage (..),
    WatchmanConfig (..),
    Workspace (..),
  )
where

import Data.Aeson qualified as Aeson
import Data.Vector (Vector)
import Relude.Applicative (pure)
import Relude.Base (Eq, Generic, Show, Type)
import Relude.Container (fromList)
import Relude.Function (($))
import Relude.Functor ((<$>))
import Relude.String (Text)
import Toml.FromValue qualified as Toml

type Workspace :: Type
newtype Workspace = Workspace
  { rustMembers :: Vector Text
  }
  deriving stock (Show, Eq)

instance Toml.FromValue Workspace where
  fromValue = Toml.parseTableFromValue $ do
    rm <- fromList <$> Toml.reqKey "rust_members"
    pure Workspace {rustMembers = rm}

type GleamPackage :: Type
data GleamPackage = GleamPackage
  { dir :: Text,
    name :: Text,
    deps :: Vector Text
  }
  deriving stock (Show, Eq, Generic)

watchmanConfigOptions :: Aeson.Options
watchmanConfigOptions =
  Aeson.defaultOptions
    { Aeson.fieldLabelModifier = Aeson.camelTo2 '_'
    }

type WatchmanConfig :: Type
newtype WatchmanConfig = WatchmanConfig
  { ignoreDirs :: Vector Text
  }
  deriving stock (Show, Eq, Generic)

instance Aeson.ToJSON WatchmanConfig where
  toJSON :: WatchmanConfig -> Aeson.Value
  toJSON = Aeson.genericToJSON watchmanConfigOptions
  toEncoding :: WatchmanConfig -> Aeson.Encoding
  toEncoding = Aeson.genericToEncoding watchmanConfigOptions
