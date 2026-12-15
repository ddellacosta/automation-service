module Service.DeviceService
 ( init
 )
where

import Text.Pretty.Simple (pPrintLightBg)

import Data.Foldable (foldl')
import Data.Functor ((<&>))
import qualified Data.HashMap.Strict as M
import Data.Traversable (for)
import qualified Data.Vector as V
import Prelude (IO, (.), ($), (<$>), (<>), (/=), filter, pure)
import Service.Adapters.Event (AdapterEvent(..), DeviceEvent(..))
import Service.DeviceService.ClientMessage (ClientId, ClientRequest(..), ClientUpdate(..), SubscriptionTarget(..))
import UnliftIO.Async (Async, async)
import UnliftIO.STM (TBQueue, TVar, atomically, modifyTVar', newTBQueueIO, newTVarIO, readTBQueue)


init :: TBQueue AdapterEvent -> IO (Async ())
init adapterEvents = do
  clientRequests <- newTBQueueIO 1024

  subscriptions <- newTVarIO M.empty
  clientHandles <- newTVarIO M.empty

  async $ listenForAdapterEvents
  async $ listenForClientRequests clientRequests subscriptions clientHandles

  where
    listenForAdapterEvents = do
      event <- atomically $ readTBQueue adapterEvents
      case event of
        AdapterDeviceEvent (InventoryChanged inventory) -> do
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
      -> TVar (M.HashMap SubscriptionTarget (V.Vector ClientId))
      -> TVar (M.HashMap ClientId (TBQueue ClientUpdate))
      -> IO ()
    listenForClientRequests clientRequests subscriptions clientHandles = do
      request <- atomically $ readTBQueue clientRequests
      case request of
        ClientConnected clientId clientUpdates ->
          atomically $ modifyTVar' clientHandles $ \clientHandles' ->
            M.insert clientId clientUpdates clientHandles'

        ClientDisconnected clientId ->
          atomically $ modifyTVar' subscriptions $ \subscriptions' ->
            M.map (V.filter (/= clientId)) subscriptions'

        ClientSubscribe clientId subscriptionTargets ->
          atomically $ modifyTVar' subscriptions $ \subscriptions' ->
            foldl' 
              (\sts target ->
                 M.insertWith (<>) target (V.singleton clientId) sts 
              )
              subscriptions'
              subscriptionTargets

        ClientUnsubscribe clientId subscriptionTargets ->
          atomically $ modifyTVar' subscriptions $ \subscriptions' ->
            foldl' 
              (\sts target ->
                 M.alter (V.filter (/= clientId) <$>) target sts
              )
              subscriptions'
              subscriptionTargets

        ClientRequestStateChange _clientId _subscriptionTarget _deltas ->
          -- dispatch back to adapterService...so we need a queue for that
          pure ()

      listenForClientRequests clientRequests subscriptions clientHandles
