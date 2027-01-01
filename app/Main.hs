module Main (main) where

import Prelude hiding (log)

import Control.Lens ((^.))
import Control.Lens.Unsound (lensProduct)
import qualified Data.HashMap.Strict as M
import qualified Data.HashSet as Set
import qualified Network.MQTT.Client as MQTT
import Network.MQTT.Topic (toFilter)
import qualified Service.App as App
import Service.App (Logger)
import qualified Service.Daemon as Daemon
import qualified Service.Env as Env
import Service.Env (Config, Subscriptions, logLevel, mqttConfig)
import Service.MQTT.Client (initMQTTClient, mqttClientCallback)
import System.Log.FastLogger (TimedFastLogger, newTimedFastLogger)
import UnliftIO.STM (TVar, newTBQueueIO, newTVarIO, readTVarIO)

import Service.Adapters.DeviceStore (DeviceStore(..))
import qualified Service.Adapters as Adapters
import qualified Service.Adapters.MQTT as AdapterMQTT
import qualified Service.Adapters.ESPHome as ESPHomeAdapter
import qualified Service.Adapters.Zigbee2MQTT as Z2MAdapter
import qualified Service.DeviceService as DeviceService

configFilePath :: FilePath
configFilePath = "config/config.dhall"

mkLogger :: Config -> IO (TimedFastLogger, IO ())
mkLogger config' = do
  (fmtTime, logType) <- App.loggerConfig config'
  -- TODO handle failure to open/write to file properly
  (tfLogger, cleanup) <- newTimedFastLogger fmtTime logType
  pure (tfLogger, cleanup)

mkMQTTClient
  :: (Logger logger)
  => Config
  -> logger
  -> TVar Subscriptions
  -> IO (MQTT.MQTTClient, IO ())
mkMQTTClient config logger subscriptions = do
  subscriptions' <- readTVarIO subscriptions

  let
    (mqttConfig', logLevelSet) = config ^. lensProduct mqttConfig logLevel
    mqttSubs = flip M.foldMapWithKey subscriptions' $ \topic _action ->
      [(toFilter topic, MQTT.subOptions)]

  deviceStore <- newTVarIO $ DeviceStore M.empty M.empty M.empty 0

  -- each transport's callbacks are initialized with a queue for dispatching messages from MQTT handler -> individual adapter service for incoming schema and state updates
  z2mIngress <- newTBQueueIO 1024
  esphomeIngress <- newTBQueueIO 1024
  adapterEvents <- newTBQueueIO 1024
  adapterCommands <- newTBQueueIO 1024

  stateTopics <- newTVarIO Set.empty

  let
    discoveryPrefix = "esphome-discovery"
    topicCallbacks =
      [ ESPHomeAdapter.topicCallback
          discoveryPrefix stateTopics esphomeIngress
      , Z2MAdapter.topicCallback z2mIngress
      ]
  
  (_clientRequests, _adapterEventsAsync, _clientRequestsAsync) <-
    DeviceService.init adapterEvents adapterCommands

  mc2 <- AdapterMQTT.initMQTTClient
    (AdapterMQTT.mqttClientCallback topicCallbacks)
    mqttConfig'

  let
    adapters =
      [ Z2MAdapter.initAdapter z2mIngress adapterEvents mc2 deviceStore
      , ESPHomeAdapter.initAdapter
          discoveryPrefix stateTopics deviceStore esphomeIngress adapterEvents mc2
      ]

  Adapters.initAdapters
    mc2
    deviceStore
    adapterEvents
    adapterCommands
    adapters

  -- handle errors from not being able to connect, etc.?
  mc <- initMQTTClient (mqttClientCallback logLevelSet logger subscriptions) mqttConfig'
  (_eithers, _props) <- MQTT.subscribe mc mqttSubs []

  pure (mc, MQTT.normalDisconnect mc)


main :: IO ()
main = Env.initialize configFilePath mkLogger mkMQTTClient
  >>= flip App.runAutomationService Daemon.run

--
-- PR1 TODO
--
-- update Device/Group logic to be general
--   * moves transport-type parsing into individual transport modules
--   * Device type becomes a generalized shell that can hold any transport Device, ditto Group
-- 
-- build DeviceService
--   * takes in messages about deltas and schema updates and broadcasts out to clients
--   * takes in messages from clients and dispatches back to adapter service (or elsewhere?) as need be
-- 
-- sketch out a mock client...in tests? 
--

-- STM NOTES
--
--   each per-module topicCallbacks is initialized with a MQTT Client <-> Per-Transport Adapter TBQueue
-- 
--   handlers for all adapters send to same deviceUpdatesChan (frontendUpdatesChan should be domain of DeviceService) TChan to communicate w/DeviceService
-- 
--   adapters receive messages from DeviceService (in particular state deltas), I still think this should be at least a TChan, maybe a TBQueue, as this needs to be handled by the adapters and sent out per transport, and the adapters need to be responsible both for updating state optimistically (right?) and ensuring the message gets dispatched to the transport correctly. It may be possible to have a adapterHandle.publishDelta() or whatever but that in turn then needs to push a message onto a queue so seems low-value.
-- 
--   deviceService sends to deviceServiceOutChan (maybe broadcast TChan via dupTChan?), receives on single ingress TBQueues/TChans from clients, each of which gets access to the same channel/bounded queue?
