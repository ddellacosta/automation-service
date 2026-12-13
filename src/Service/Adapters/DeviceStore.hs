{-# LANGUAGE TemplateHaskell #-}

module Service.Adapters.DeviceStore
 ( DeltaBatch
 , DeviceState
 , DeviceStore(..)
 , devices
 , deviceState
 , groups
 , modifyDeviceStore'
 , version
 )
where

import Control.Lens ((%~), makeFieldsNoPrefix)
import Data.Aeson (ToJSON(..), Value, defaultOptions, genericToEncoding)
import qualified Data.HashMap.Strict as M
import Data.Word (Word64)
import GHC.Generics (Generic)
import Prelude ((.), ($), (+), Eq, Show)
import Service.Adapters.Capability (Address)
import Service.Adapters.Device (Device(..), DeviceId)
import Service.Adapters.Group (Group, GroupId)
import UnliftIO.STM (STM, TVar, modifyTVar')

type DeviceState = M.HashMap Address Value

data DeviceStore = DeviceStore
  { _devices :: M.HashMap DeviceId Device
  , _deviceState :: M.HashMap DeviceId DeviceState
  , _groups :: M.HashMap GroupId Group
  , _version :: !Word64
  } deriving (Eq, Generic, Show)

makeFieldsNoPrefix ''DeviceStore

instance ToJSON DeviceStore where
  toEncoding = genericToEncoding defaultOptions

type DeltaBatch = (DeviceId, [(Address, Value)])

modifyDeviceStore' :: TVar DeviceStore -> (DeviceStore -> DeviceStore) -> STM ()
modifyDeviceStore' deviceStore updateDeviceStore =
  modifyTVar' deviceStore $ updateDeviceStore . (version %~ (+ 1))
