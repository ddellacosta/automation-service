module Service.Adapters.Event
 ( AdapterEvent(..)
 , DeviceEvent(..)
 , InventoryChange(..)
 , StateDeltas
 )
where

import Data.Aeson (Value)
import Service.Adapters.Device (Device, DeviceId)
import Service.Adapters.Group (Group, GroupId)
import Service.Adapters.Capability (Address)

data InventoryChange
  = DeviceUpserted Device
  | DeviceRemoved DeviceId
  | GroupUpserted Group
  | GroupRemoved GroupId
  deriving (Show)

type StateDeltas = [(DeviceId, [(Address, Value)])]

data DeviceEvent
  = InventoryChanged [InventoryChange]
  | StateChanged StateDeltas
  deriving (Show)

-- adapter -> DeviceService
data AdapterEvent
  = AdapterDeviceEvent DeviceEvent
  deriving (Show)


-- -- DeviceService -> adapter (if not a direct API call)
-- data AdapterCommand
  -- don't think we want Target?
--   = PublishDelta Target [(Address, Value)]
