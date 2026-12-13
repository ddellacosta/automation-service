module Service.DeviceService
 ( init
 )
where

import Text.Pretty.Simple (pPrintLightBg)

import Prelude (IO, ($), pure)
import Service.Adapters.Event (AdapterEvent(..))
import UnliftIO.Async (Async, async)
import UnliftIO.STM (TBQueue, atomically, readTBQueue)

init :: TBQueue AdapterEvent -> IO (Async ())
init adapterEvents = do
  async $ go
  where
    go = do
      event <- atomically $ readTBQueue adapterEvents
      case event of
        InventoryChanged inventory ->
          -- dumps out A LOT
          -- pPrintLightBg inventory
          pure ()

        StateChanged stateDeltas ->
          -- Why is this not dumping anything out at all?
          pPrintLightBg stateDeltas
      go
