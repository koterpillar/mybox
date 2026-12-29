module Mybox.Version where

import Data.Time.Clock

import Mybox.Aeson
import Mybox.Prelude

data Version = Version
  { version :: Text
  , releasedAt :: Maybe UTCTime
  }
  deriving (Eq, Generic, Ord, Show)

instance FromJSON Version

instance ToJSON Version where
  toJSON = genericToJSON defaultOptions{omitNothingFields = True}
  toEncoding = genericToEncoding defaultOptions{omitNothingFields = True}

mkVersion :: Text -> Version
mkVersion version = Version{version, releasedAt = Nothing}
