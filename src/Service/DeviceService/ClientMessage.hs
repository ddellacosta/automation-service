module Service.DeviceService.ClientMessage
 ( ClientId
 , ClientRequest(..)
 , ClientRequests
 , ClientUpdate(..)
 , SubscriptionTarget(..)
 )
where

import Data.Aeson (Value)
import Data.Hashable (Hashable (..))
import qualified Data.Text as T
import GHC.Generics (Generic)
import Service.Adapters.Capability (Address)
import Service.Adapters.Device (DeviceId)
import Service.Adapters.Event (DeviceEvent)
import Service.Adapters.Group (GroupId)
import UnliftIO.STM (TBQueue)

type ClientId = T.Text

--
-- DeviceService -> client
--
data ClientUpdate
  = ClientDeviceEvent DeviceEvent
  -- | ClientSnapshot Snapshot
  -- | ClientRequestRejected ...
  -- | ClientError ...
  deriving (Show)

data SubscriptionTarget
  = DeviceTarget DeviceId
  | GroupTarget GroupId
  deriving (Eq, Generic, Show)

instance Hashable SubscriptionTarget

--
-- client -> DeviceService
--
data ClientRequest
  = ClientConnected ClientId (TBQueue ClientUpdate)
  | ClientDisconnected ClientId
  | ClientSubscribe ClientId [SubscriptionTarget]
  | ClientUnsubscribe ClientId [SubscriptionTarget]
  | ClientRequestStateChange ClientId SubscriptionTarget [(Address, Value)]

type ClientRequests = TBQueue ClientRequest
