{-# LANGUAGE RecordWildCards #-}

module Service.Adapters.ESPHome
 ( AdapterMessage(..)
 , initAdapter
 , topicCallback
 )
where

import Text.Pretty.Simple (pPrintLightBg)

import Data.Foldable (for_)
import qualified Data.HashSet as Set
import Data.HashSet (HashSet)
import qualified Data.Text as T
import qualified Network.MQTT.Client as MQTT
import Network.MQTT.Client (MQTTClient)
import Network.MQTT.Topic (Topic, mkFilter, unTopic)
import Prelude (Bool(..), IO, (.), ($), (<>), otherwise, pure)
import Service.Adapters.DeviceStore (DeviceStore)
import Service.Adapters.Event (AdapterEvent(..), DeviceEvent(..))
import Service.Adapters.MQTT (Msg)
import UnliftIO.STM (TBQueue, TVar, atomically, readTBQueue, readTVarIO, writeTBQueue)

data AdapterMessage
  = DeviceSchemaUpdate Topic Msg
  | DeviceStateUpdate Topic Msg

topicCallback
  :: T.Text
  -> TVar (HashSet Topic)
  -> TBQueue AdapterMessage
  -> (Topic -> Msg -> IO ())
topicCallback discoveryPrefix stateTopics esphomeIngress =
  \topic msg -> do
    stateTopics' <- readTVarIO stateTopics
    atomically $
      case topic of
        _topic
          | matchesESPHome discoveryPrefix topic ->
              writeTBQueue esphomeIngress $ DeviceSchemaUpdate topic msg
          | Set.member topic stateTopics' ->
              writeTBQueue esphomeIngress $ DeviceStateUpdate topic msg
          | otherwise ->
              pure ()
  where
    matchesESPHome :: T.Text -> Topic -> Bool
    matchesESPHome discoveryPrefix' =
      T.isPrefixOf discoveryPrefix' . unTopic

initAdapter
  :: T.Text
  -> TVar (HashSet Topic)
  -> TVar DeviceStore
  -> TBQueue AdapterMessage
  -> TBQueue AdapterEvent
  -> MQTTClient
  -> IO ()
initAdapter
  discoveryPrefix _stateTopics _deviceStore esphomeIngress _adapterEvents mc = do 

  for_ (mkFilter $ discoveryPrefix <> "/#") $ \topic ->
    MQTT.subscribe mc [(topic, MQTT.subOptions)] []

  go

  where
    go = do
      adapterEvent <- atomically $ readTBQueue esphomeIngress

      case adapterEvent of
        DeviceSchemaUpdate topic msg -> do
          pPrintLightBg $ "ESPHOME SCHEMA TOPIC " <> topic
          pPrintLightBg $ "ESPHOME SCHEMA MSG " <> msg

        DeviceStateUpdate topic msg -> do
          pPrintLightBg $ "ESPHOME STATE TOPIC " <> topic
          pPrintLightBg $ "ESPHOME STATE MSG " <> msg
      go
