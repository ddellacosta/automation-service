module Service.Adapters
 ( initAdapters
 )
where

import Text.Pretty.Simple (pPrintLightBg)

import Control.Lens ((^?), ix)
import Control.Monad (void)
import Data.Traversable (for)
import Network.MQTT.Client (MQTTClient)
import Prelude (IO, (.), ($), (=<<), pure)
import Service.Adapters.Event (AdapterCommand(..), AdapterEvent)
import Service.Adapters.DeviceStore (DeviceStore(..), devices)
import UnliftIO.Async (async)
import UnliftIO.STM (TBQueue, TVar, atomically, readTBQueue, readTVarIO)

initAdapters
  :: MQTTClient
  -> TVar DeviceStore
  -> TBQueue AdapterEvent
  -> TBQueue AdapterCommand
  -> [IO ()]
  -> IO ()
initAdapters _mc deviceStore _adapterEvents adapterCommands adapters = do

  -- return handles or store them for cleanup
  _handles <- for adapters $ async
  
  void $ async $
    let
      go :: IO ()
      go = do
        command <- atomically $ readTBQueue adapterCommands
        case command of
          PublishDelta deviceId _deltas -> do
            deviceStore' <- readTVarIO deviceStore
            let
              device = deviceStore' ^? devices . ix deviceId
            pPrintLightBg device
            pure ()

--         --   -- this represents a command coming _back_ from the frontend
--         --   -- to be processed
--         --   FDeviceCommandReceived (deviceId, deltas) -> do
--         --     pPrintLightBg ("FDeviceCommandReceived" :: String)
--         --         
--         --     let
--         --       mDeviceName = (devices deviceStore') ^? ix deviceId . name
--         --       stateUpdate = encode $ Z2MAdapter.deltasToState deviceStore' (deviceId, deltas)
-- 
--         --     pPrintLightBg $ mDeviceName
--         --     pPrintLightBg $ stateUpdate 
-- 
--         --     for_ mDeviceName $ \deviceName ->
--         --       for_ (mkTopic $ "zigbee2mqtt/" <> deviceName <> "/set") $ \topic ->
--         --         MQTT.publish mc topic stateUpdate False

          _ ->
            pure ()
        go
    in
      go

  pure ()

--   -- frontend (receiving) mock
--   void $ async $
--     let
--       go :: String -> IO ()
--       go stage = do
--         -- when we start this we deliberately send an initial
--         -- DevicesUpdated message to ensure the initial snapshot is sent:
--         -- when (stage == "init") $
--         --   atomically $ writeTChan frontendUpdatesChan FDevicesUpdated
--         -- frontendUpdate <- atomically $ readTChan frontendUpdatesChanListener
--         -- deviceStore' <- readTVarIO deviceStore
-- 
--         -- case frontendUpdate of
--         --   FDevicesUpdated -> do
--         --     pPrintLightBg ("FDevicesUpdated" :: String)
--         --     -- pPrintLightBg $ encodePretty deviceStore'
--         --     -- LBS8.hPutStrLn stdout $ encode deviceStore'
-- 
--         --   FGroupsUpdated -> do
--         --     pPrintLightBg ("FGroupsUpdated" :: String)
--         --     pPrintLightBg $ encodePretty (groups deviceStore')
-- 
--         --   FDeviceStateUpdated (deviceId, deltas) -> do
--         --     pPrintLightBg ("FDeviceStateUpdated" :: String)
--         --     -- pPrintLightBg "deltas"
--         --     LBS8.hPutStrLn stdout $ encode (deviceId, deltas)
--         --     -- putStrLn $ encode $ M.fromList [(deviceId, M.fromList deltas)]
--         --     -- pPrintLightBg $ encode deviceId
-- 
-- 
--         go "run"
--     in
--       go "init"
