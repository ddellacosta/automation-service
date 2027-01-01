{-# LANGUAGE TemplateHaskell #-}

module Service.Adapters.Capability
  ( Access(..)
  , Address
  , Capabilities
  , Capability(..)
  , ItemType(..)
  , Kind(..)
  , NumericPreset(..)
  , _Binary
  , _Composite
  , _Enum
  , _List
  , _Numeric
  , _Text
  , access
  , description
  , itemType
  , kind
  , label
  , lengthMax
  , lengthMin
  , pDescription
  , pName
  , pValue
  , presets
  , unit
  , valueMax
  , valueMin
  , valueOff
  , valueOn
  , valueStep
  , valueToggle
  , values
  )
where

import Control.Lens (makeClassyPrisms, makeFieldsNoPrefix)
import Data.Aeson (ToJSON(..), defaultOptions, genericToEncoding)
import qualified Data.HashMap.Strict as M
import Data.HashSet (HashSet)
import Data.Hashable (Hashable (..))
import Data.Maybe (Maybe(..))
import qualified Data.Text as T
import GHC.Generics (Generic)
import Prelude (Double, Eq, Int, Show)

data NumericPreset = NumericPreset
  { _pName :: T.Text
  , _pValue :: Int
  , _pDescription :: T.Text
  } deriving (Eq, Generic, Show)

makeFieldsNoPrefix ''NumericPreset

instance ToJSON NumericPreset where
  toEncoding = genericToEncoding defaultOptions


data ItemType = ItemType
  { _itName :: T.Text
  , _itLabel :: T.Text
  , _itDescription :: Maybe T.Text
  , _itKind :: Kind
  } deriving (Eq, Generic, Show)

instance ToJSON ItemType where
  toEncoding = genericToEncoding defaultOptions


data Kind
  = Binary
    { _valueOn :: T.Text
    , _valueOff :: T.Text
    , _valueToggle :: Maybe T.Text
    }
  -- Will these show up at all? Only via list item types, never as a
  -- top-level capability
  | Composite 
  | Enum
    { _values :: [ T.Text ] }
  | List
    { _itemType :: ItemType
    , _lengthMin :: Maybe Int
    , _lengthMax :: Maybe Int
    } 
  | Numeric
    { _unit :: Maybe T.Text
    , _valueMax :: Maybe Int
    , _valueMin :: Maybe Int
    , _valueStep :: Maybe Double
    , _presets :: [NumericPreset]
    }
  | Text
  deriving (Eq, Generic, Show)

instance ToJSON Kind where
  toEncoding = genericToEncoding defaultOptions

makeFieldsNoPrefix ''Kind
makeClassyPrisms ''Kind

-- |
-- | https://www.zigbee2mqtt.io/guide/usage/exposes.html#access
-- |
data Access
  = Reports
  | Writeable
  | Readable -- implies Reports as well for Zigbee2MQTT, but may not for Matter
  deriving (Eq, Generic, Show)

instance ToJSON Access where
  toEncoding = genericToEncoding defaultOptions

instance Hashable Access

data Capability = Capability
  { _label :: T.Text
  , _description :: Maybe T.Text
  , _kind :: Kind
  , _access :: HashSet Access
  } deriving (Eq, Generic, Show)

makeFieldsNoPrefix ''Capability

instance ToJSON Capability where
  toEncoding = genericToEncoding defaultOptions

type Capabilities = M.HashMap Address Capability

--
-- from capability property
--
type Address = T.Text
