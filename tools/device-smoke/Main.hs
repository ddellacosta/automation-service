module Main (main) where

import Prelude (Bool(..), Double, FilePath, Int, IO, ($), (<>), (*), (/), (==), fromIntegral, otherwise, pure)

import Control.Lens ((^.))
import Control.Monad (void)
import Data.Aeson (Value(..), toJSON)
import qualified Data.HashMap.Strict as M
-- import qualified Network.MQTT.Client as MQTT
-- import Network.MQTT.Topic (toFilter)
-- import qualified Service.App as App
-- import Service.App (Logger)
-- import qualified Service.Daemon as Daemon
-- import qualified Service.Env as Env
import Service.Env (mqttConfig)
-- import Service.MQTT.Client (initMQTTClient, mqttClientCallback)
-- import System.Log.FastLogger (TimedFastLogger, newTimedFastLogger)
import UnliftIO.STM (newTBQueueIO, newTVarIO)
import UnliftIO.Async (async)
import UnliftIO.Concurrent (threadDelay)

import Service.Adapters.DeviceStore (DeviceStore(..))
import qualified Service.Adapters as Adapters
import qualified Service.Adapters.MQTT as AdapterMQTT
import qualified Service.Adapters.ESPHome as ESPHomeAdapter
import qualified Service.Adapters.Zigbee2MQTT as Z2MAdapter
import qualified Service.DeviceService as DeviceService

import System.Random (randomRIO)

import Dhall (inputFile)
import Service.Env.Config (configDecoder)

configFilePath :: FilePath
configFilePath = "config/config.dhall"

main :: IO ()
main = do
  config <- inputFile configDecoder configFilePath

  let
    mqttConfig' = config ^. mqttConfig

  deviceStore <- newTVarIO $ DeviceStore M.empty M.empty M.empty 0

  -- each transport's callbacks are initialized with a queue for dispatching messages from MQTT handler -> individual adapter service for incoming schema and state updates
  z2mIngress <- newTBQueueIO 1024
  esphomeIngress <- newTBQueueIO 1024
  adapterEvents <- newTBQueueIO 1024
  adapterCommands <- newTBQueueIO 1024

  let
    topicCallbacks =
         (ESPHomeAdapter.topicCallbacks deviceStore esphomeIngress)
      <> (Z2MAdapter.topicCallbacks deviceStore z2mIngress)
  
  (_clientRequests, _adapterEventsAsync, _clientRequestsAsync) <-
    DeviceService.init adapterEvents adapterCommands

  mc2 <- AdapterMQTT.initMQTTClient
    (AdapterMQTT.mqttClientCallback topicCallbacks)
    mqttConfig'


  let
    adapters =
      [ Z2MAdapter.initAdapter z2mIngress adapterEvents mc2 deviceStore
      , ESPHomeAdapter.initAdapter esphomeIngress adapterEvents mc2 deviceStore
      ]

  Adapters.initAdapters
    mc2
    deviceStore
    adapterEvents
    adapterCommands
    adapters

  threadDelay $ 1000 * 1000

  -- mock frontend
  runSmokeTest

  pure ()


runSmokeTest :: IO ()
runSmokeTest = do

  void $ async $
    let
      go :: Int -> IO ()
      go which = do
        -- give this a good wait before we actually attempt to send
        -- anything so everything is ready to go
        threadDelay $ 10000 * 1000
  
        colorXQnt <- randomRIO (0, 800) :: IO Int
        colorYQnt <- randomRIO (0, 900) :: IO Int
  
        let
          colorX = fromIntegral colorXQnt / 1000 :: Double
          colorY = fromIntegral colorYQnt / 1000 :: Double
          basementBlackSigneDeltas
            | which == 0 =
              ("0x001788010c52373e"
              , [ ("state", Bool False) ]
              )
            | otherwise =
              ("0x001788010c52373e"
              , [ ("state", Bool True)
                , ("color.x", toJSON colorX)
                , ("color.y", toJSON colorY)
                , ("brightness", Number 125)
                ]
              )
  
        -- messing around to prove this sets too
        -- atomically $
        --   writeTChan frontendUpdatesChan $
        --     FDeviceCommandReceived basementBlackSigneDeltas
  
        if which == 0 then
          go 1
        else
          go 0
    in
      go 1
  
  
