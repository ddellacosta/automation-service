{-# LANGUAGE TemplateHaskell #-}

module Service.DeviceService
 ( init
 )
where

import Text.Pretty.Simple (pPrintLightBg)

import Control.Lens ((%~), (&), makeFieldsNoPrefix)
import Data.Foldable (foldl')
import qualified Data.HashMap.Strict as M
import qualified Data.Vector as V
import Prelude (IO, ($), (<$>), (<>), (/=), pure)
import Service.Adapters.Event (AdapterEvent(..), AdapterCommand(..), DeviceEvent(..))
import Service.DeviceService.ClientMessage (ClientId, ClientRequest(..), ClientRequests, ClientUpdate(..), SubscriptionTarget(..))
import UnliftIO.Async (Async, async)
import UnliftIO.STM (TBQueue, TVar, atomically, modifyTVar', newTBQueueIO, newTVarIO, readTBQueue)

type Subscriptions = M.HashMap SubscriptionTarget (V.Vector ClientId)
type ClientHandles = M.HashMap ClientId (TBQueue ClientUpdate)

data State
  = State
  { _subscriptions :: Subscriptions
  , _clientHandles :: ClientHandles
  }

makeFieldsNoPrefix ''State


init :: TBQueue AdapterEvent -> TBQueue AdapterCommand -> IO (ClientRequests, Async (), Async ())
init adapterEvents _adapterCommands = do
  clientRequests <- newTBQueueIO 1024

  deviceServiceState <- newTVarIO $ State M.empty M.empty

  adapterEventsAsync <- async $ listenForAdapterEvents
  clientRequestsAsync <- async $ listenForClientRequests clientRequests deviceServiceState

  pure (clientRequests, adapterEventsAsync, clientRequestsAsync)

  where
    listenForAdapterEvents = do
      event <- atomically $ readTBQueue adapterEvents
      case event of
        AdapterDeviceEvent (InventoryChanged _inventory) -> do
          -- dumps out A LOT
          -- pPrintLightBg inventory

          -- sends updates to all registered clients of any device in deviceRegistrations
          -- ditto groupRegistrations
          pure ()

        AdapterDeviceEvent (StateChanged stateDeltas) ->
          -- Why is this not dumping anything out at all?
          pPrintLightBg stateDeltas

      listenForAdapterEvents

    listenForClientRequests
      :: TBQueue ClientRequest
      -> TVar State
      -> IO ()
    listenForClientRequests clientRequests' state  = do
      request <- atomically $ readTBQueue clientRequests'
      case request of
        ClientConnected clientId clientUpdates ->
          atomically $ modifyTVar' state $ \state' ->
            state' & clientHandles %~ M.insert clientId clientUpdates

        ClientDisconnected clientId ->
          atomically $ modifyTVar' state $ \state' ->
            state' & subscriptions %~ M.map (V.filter (/= clientId))

        ClientSubscribe clientId subscriptionTargets ->
          atomically $ modifyTVar' state $
            subscriptions %~ \subscriptions' ->
              foldl'
                (\sts target ->
                   M.insertWith (<>) target (V.singleton clientId) sts 
                )
                subscriptions'
                subscriptionTargets

        ClientUnsubscribe clientId subscriptionTargets ->
          atomically $ modifyTVar' state $
            subscriptions %~ \subscriptions' ->
              foldl' 
                (\sts target ->
                   M.alter (V.filter (/= clientId) <$>) target sts
                )
                subscriptions'
                subscriptionTargets

        ClientRequestStateChange _clientId _subscriptionTarget _deltas ->
          -- dispatch back to adapterService...so we need a queue for that
          pure ()

      listenForClientRequests clientRequests' state
