module Service.Adapters.Transport
 ( Transport(..)
 )
where

import Data.Aeson (ToJSON(..), defaultOptions, genericToEncoding)
import Data.Hashable (Hashable (..))
import GHC.Generics (Generic)
import Prelude (Eq, Ord, Show)

data Transport
  = ESPHome
  | Matter -- eventually
  | Zigbee2MQTT
  deriving (Eq, Ord, Show, Generic)

instance Hashable Transport

instance ToJSON Transport where
  toEncoding = genericToEncoding defaultOptions
