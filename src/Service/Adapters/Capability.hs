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
  , parseKind
  , presets
  , readable
  , reports
  , toAccess
  , unit
  , valueMax
  , valueMin
  , valueOff
  , valueOn
  , valueStep
  , valueToggle
  , values
  , writeable
  )
where

import Control.Lens (makeClassyPrisms, makeFieldsNoPrefix)
import Data.Aeson (FromJSON(..), Object, ToJSON(..), (.:), (.:?), defaultOptions, genericToEncoding, withObject)
import Data.Aeson.Types (Parser)
import Data.Bits ((.&.))
import Data.Foldable (foldl')
import qualified Data.HashMap.Strict as M
import qualified Data.HashSet as HS
import Data.HashSet (HashSet)
import Data.Hashable (Hashable (..))
import Data.Maybe (Maybe(..))
import qualified Data.Text as T
import Data.Traversable (for)
import Data.Vector (toList)
import GHC.Generics (Generic)
import Prelude (Bool, Double, Eq, Int, Show, ($), (<$>), (<*>), (=<<), (>), pure)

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

reports, writeable, readable :: Int -> Bool
reports a = 1 .&. a > 0
writeable a = 2 .&. a > 0
readable a = 4 .&. a > 0

toAccess :: Int -> HashSet Access
toAccess access =
  foldl'
  (\accessSet (accessPred, accessVal) ->
     if accessPred access
     then
       HS.insert accessVal accessSet
     else
       accessSet
  )
  HS.empty
  [(reports, Reports), (writeable, Writeable), (readable, Readable)]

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

instance FromJSON NumericPreset where
  parseJSON = withObject "NumericPreset" $ \np ->
    NumericPreset
    <$> np .: "name"
    <*> np .: "value"
    <*> np .: "description"

-- probably need to handle an exception here as this isn't exhaustive,
-- or make a null type or something or pick a default, but don't like
-- any of those options really
parseKind :: Object -> T.Text -> Parser Kind
parseKind capObj = \case
 "binary" -> do
   valueOn' <- capObj .: "value_on"
   valueOff' <- capObj .: "value_off"
   valueToggle' <- capObj .:? "value_toggle"
   pure $ Binary valueOn' valueOff' valueToggle'
 "composite" -> pure Composite
 "enum" -> Enum <$> capObj .: "values"
 "list" -> do
   itemType' <- capObj .: "item_type"
   lengthMin' <- capObj .:? "length_min"
   lengthMax' <- capObj .:? "length_max"
   parsedItemType <- parseJSON itemType'
   pure $ List parsedItemType lengthMin' lengthMax'
 "numeric" -> do
   unit' <- capObj .:? "unit"
   valueMax' <- capObj .:? "value_max"
   valueMin' <- capObj .:? "value_min"
   valueStep' <- capObj .:? "value_step"
   mPresets <- capObj .:? "presets"
   parsedPresets <- case mPresets of
     Just presets' -> for (toList presets') parseJSON
     Nothing -> pure []
   pure $ Numeric unit' valueMax' valueMin' valueStep' parsedPresets
 "text" -> pure Text

instance FromJSON ItemType where
  parseJSON = withObject "ItemType" $ \c -> do
    name' <- c .: "name"
    label' <- c .: "label"
    description' <- c .:? "description"
    kind' <- parseKind c =<< c .: "type"
    pure $
      ItemType
        name'
        label'
        description'
        kind'
