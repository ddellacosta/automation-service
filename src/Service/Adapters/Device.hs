{-# LANGUAGE TemplateHaskell #-}

module Service.Adapters.Device
  ( Device(..)
  , DeviceId(..)
  , capabilities
  , deviceId
  , manufacturer
  , modelId
  , name
  , source
  )
where

import Control.Lens (makeFieldsNoPrefix)
import Data.Aeson (ToJSON(..), ToJSONKey(..), defaultJSONKeyOptions, defaultOptions, genericToEncoding, genericToJSONKey)
import Data.Hashable (Hashable (..))
import Data.Maybe (Maybe(..))
import qualified Data.Text as T
import GHC.Generics (Generic)
import Service.Adapters.Capability (Capabilities)
import Service.Adapters.Transport (Transport(..))
import Prelude (Eq, Ord, Show)

newtype DeviceId = DeviceId T.Text
  deriving (Eq, Ord, Hashable, Show, Generic)

instance ToJSON DeviceId where
  toEncoding = genericToEncoding defaultOptions

instance ToJSONKey DeviceId where
  toJSONKey = genericToJSONKey defaultJSONKeyOptions

data Device = Device
  { _source :: Transport
  , _name :: T.Text
  , _deviceId :: DeviceId
  , _manufacturer :: Maybe T.Text
  , _modelId :: Maybe T.Text
  , _capabilities :: Capabilities
  } deriving (Eq, Generic, Show)

makeFieldsNoPrefix ''Device

--
-- TODO client spec for Device schema
--
instance ToJSON Device where
  toEncoding = genericToEncoding defaultOptions
