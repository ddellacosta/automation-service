module Service.Adapters
 ( initAdapters
 )
where

-- import Text.Pretty.Simple (pPrintLightBg)

import Data.Traversable (for)
import Network.MQTT.Client (MQTTClient)
import Prelude (IO, ($), (=<<), pure)
import Service.Adapters.Event (AdapterEvent)
import Service.Adapters.DeviceStore (DeviceStore(..))
import UnliftIO.Async (async, waitCatch)
import UnliftIO.STM (TBQueue, TVar)

initAdapters
  :: MQTTClient
  -> TVar DeviceStore
  -> TBQueue AdapterEvent
  -> [TBQueue AdapterEvent -> MQTTClient -> TVar DeviceStore -> IO ()]
  -> IO ()
initAdapters mc deviceStore adapterEvents adapters = do

  -- return handles or store them for cleanup
  _handles <- for adapters $ \adapter ->
    async $ adapter adapterEvents mc deviceStore
  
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
-- 
--         go "run"
--     in
--       go "init"
-- 
--   -- running this in a separate thread as its meant to be the frontend
--   -- sending commands _back_ to the backend, and we don't want waiting
--   -- on the frontendUpdatesChanListener blocking loop above
--   void $ async $
--     let
--       go :: Int -> IO ()
--       go which = do
--         -- give this a good wait before we actually attempt to send
--         -- anything so everything is ready to go
--         threadDelay $ 10000 * 1000
-- 
--         colorXQnt <- randomRIO (0, 800) :: IO Int
--         colorYQnt <- randomRIO (0, 900) :: IO Int
-- 
--         let
--           colorX = fromIntegral colorXQnt / 1000 :: Double
--           colorY = fromIntegral colorYQnt / 1000 :: Double
--           basementBlackSigneDeltas
--             | which == 0 =
--               ("0x001788010c52373e"
--               , [ ("state", Bool False) ]
--               )
--             | otherwise =
--               ("0x001788010c52373e"
--               , [ ("state", Bool True)
--                 , ("color.x", toJSON colorX)
--                 , ("color.y", toJSON colorY)
--                 , ("brightness", Number 125)
--                 ]
--               )
-- 
--         -- messing around to prove this sets too
--         -- atomically $
--         --   writeTChan frontendUpdatesChan $
--         --     FDeviceCommandReceived basementBlackSigneDeltas
-- 
--         if which == 0 then
--           go 1
--         else
--           go 0
--     in
--       go 1
-- 
-- 
--   threadDelay $ 1000 * 1000
-- 
--   for_ ["zigbee2mqtt/bridge/devices", "zigbee2mqtt/bridge/groups", "esphome-discovery/#", "esphome/#"] $ \topicText ->
--     for_ (mkFilter topicText) $ \topic -> do
--       -- putStrLn $ "subscribing to topic " <> (show topicText)
--       MQTT.subscribe mc [(topic, MQTT.subOptions)] []
