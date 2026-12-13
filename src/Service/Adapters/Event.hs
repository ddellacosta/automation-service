module Service.Adapters.Event
 ( AdapterEvent(..)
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

-- adapter -> DeviceService
data AdapterEvent
  = InventoryChanged [InventoryChange]
  | StateChanged StateDeltas

-- -- DeviceService -> adapter (if not a direct API call)
-- data AdapterCommand
  -- don't think we want Target?
--   = PublishDelta Target [(Address, Value)]
