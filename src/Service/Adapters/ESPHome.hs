{-# LANGUAGE RecordWildCards #-}

module Service.Adapters.ESPHome
 ( AdapterMessage(..)
 , initAdapter
 , topicCallbacks
 )
where

import Text.Pretty.Simple (pPrintLightBg)

import qualified Data.Text as T
import Data.Foldable (for_)
import qualified Network.MQTT.Client as MQTT
import Network.MQTT.Client (MQTTClient)
import Network.MQTT.Topic (Topic, mkFilter, unTopic)
import Prelude (Bool(..), IO, ($), (<>), pure)
import Service.Adapters.DeviceStore (DeviceStore)
import Service.Adapters.Event (AdapterEvent(..), DeviceEvent(..))
import Service.Adapters.MQTT (Msg, TopicCallbacks(..))
import UnliftIO.STM (TBQueue, TVar, atomically, readTBQueue, writeTBQueue)

data AdapterMessage
  = DeviceUpdated Topic Msg

matchesESPHome :: Topic -> IO Bool
matchesESPHome msgTopic = pure $
  case T.splitOn "/" $ unTopic msgTopic of
    "esphome":_rest -> do
      True

    "esphome-discovery":_rest -> do
      True

    _ ->
      False

topicCallbacks :: TVar DeviceStore -> TBQueue AdapterMessage -> TopicCallbacks
topicCallbacks _deviceStore esphomeIngress
  = TopicCallbacks [(matchesESPHome, espHomeHandler esphomeIngress)]

espHomeHandler :: TBQueue AdapterMessage -> Topic -> Msg -> IO ()
espHomeHandler esphomeIngress topic msg = do
  atomically $
    writeTBQueue esphomeIngress $
      DeviceUpdated topic msg


initAdapter
  :: TBQueue AdapterMessage
  -> TBQueue AdapterEvent
  -> MQTTClient
  -> TVar DeviceStore
  -> IO ()
initAdapter esphomeIngress _adapterEvents mc _deviceStore= do 

  for_ ["esphome-discovery/#", "esphome/#"] $ \topicText ->
    for_ (mkFilter topicText) $ \topic ->
      MQTT.subscribe mc [(topic, MQTT.subOptions)] []

  go

  where
    go = do
      adapterEvent <- atomically $ readTBQueue esphomeIngress
      case adapterEvent of
        DeviceUpdated topic msg -> do
          pPrintLightBg $ "ESPHOME TOPIC " <> topic
          pPrintLightBg $ "ESPHOME MSG " <> msg
      go
