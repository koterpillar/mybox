module Mybox.Version where

import Mybox.Aeson
import Mybox.Prelude

newtype Version = Version {version :: Text}
  deriving (Eq, Generic, Ord, Show)

instance FromJSON Version

instance ToJSON Version where
  toEncoding = genericToEncoding defaultOptions
