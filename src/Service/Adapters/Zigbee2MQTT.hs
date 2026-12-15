{-# LANGUAGE RecordWildCards #-}

module Service.Adapters.Zigbee2MQTT
 ( AdapterMessage
 , deltasToState
 , initAdapter
 , topicCallbacks
 )
where

-- import Text.Pretty.Simple (pPrintLightBg)
-- import Debug.Pretty.Simple (pTraceShowM)

import Control.Lens ((^?), (^.), (^..), (.~), (&), _Just, folded, ix)
import Witherable (wither)
import Control.Monad (when)
import Data.Aeson (Value(..), (.:), (.:?), decode, eitherDecode, withObject)
import Data.Aeson.Key (fromText, toText)
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.KeyMap (foldMapWithKey)
import Data.Aeson.Types (Parser, parseEither, parseFieldMaybe, parseMaybe)
import Data.ByteString.Lazy (ByteString)
import Data.Foldable (foldl', for_)
import Data.Either (Either(..))
import qualified Data.HashMap.Strict as M
import qualified Data.HashSet as HashSet
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import qualified Data.Text as T
import Data.Traversable (traverse)
import qualified Network.MQTT.Client as MQTT
import Network.MQTT.Client (MQTTClient)
import Network.MQTT.Topic (Topic, mkFilter, mkTopic, unTopic)
import Prelude (Bool(..), Eq, IO, Show, String, (.), ($), (<$>), (=<<), (>>=), (<>), (>), (==), (/=), (&&), filter, flip, not, null, pure)
import Service.Adapters.Event (AdapterEvent(..), DeviceEvent(..), InventoryChange(..))
import Service.Adapters.Capability (Address, _Binary, kind, parseCapabilities)
import Service.Adapters.Device (Device(..), DeviceId(..), capabilities, name)
import Service.Adapters.DeviceStore (DeltaBatch, DeviceState, DeviceStore(..), devices, deviceState, groups, modifyDeviceStore')
import qualified Service.Adapters.Group as Group
import Service.Adapters.Group (Group(..))
import Service.Adapters.MQTT (Msg, TopicCallbacks(..))
import Service.Adapters.Transport as Transport
import UnliftIO.STM (TBQueue, TVar, atomically, readTBQueue, readTVar, readTVarIO, writeTBQueue)

data AdapterMessage
  = DeviceSchemaUpdate Topic Msg
  | GroupSchemaUpdate Topic Msg
  | DeviceStateUpdate Topic Msg

matchesDeviceStateTopic :: TVar DeviceStore -> Topic -> IO Bool
matchesDeviceStateTopic deviceStore msgTopic = do
  deviceStore' <- readTVarIO deviceStore

  -- TODO memoize or something
  let
    deviceNames = HashSet.fromList $ deviceStore' ^.. devices . folded . name
  
  pure $
    case T.splitOn "/" $ unTopic msgTopic of
      ["zigbee2mqtt", deviceName] ->
        HashSet.member deviceName deviceNames

      _ ->
        False

topicCallbacks :: TVar DeviceStore -> TBQueue AdapterMessage -> TopicCallbacks
topicCallbacks deviceStore z2mIngress = TopicCallbacks 
  [ ( pure . (==) "zigbee2mqtt/bridge/devices"
    , \topic msg -> atomically $ writeTBQueue z2mIngress $ DeviceSchemaUpdate topic msg
    )

  , ( pure . (==) "zigbee2mqtt/bridge/groups"
    , \topic msg -> atomically $ writeTBQueue z2mIngress $ GroupSchemaUpdate topic msg
    )

  , ( matchesDeviceStateTopic deviceStore
    , \topic msg -> atomically $ writeTBQueue z2mIngress $ DeviceStateUpdate topic msg
    )
  ]

calculateDeltas
  :: DeviceState -- M.HashMap Address Value
  -> [ (Address, Value) ]
  -> [ (Address, Value) ]
calculateDeltas currentState =
  filter (\(prop, val) -> M.lookup prop currentState /= Just val)

data StateUpdate = StateUpdate
  { deviceId :: DeviceId
  , stateValues :: [ (Address, Value) ]
  } deriving (Eq, Show)

normalizeState :: T.Text -> Value -> Maybe Device -> Value
normalizeState k v mDevice =
  case (mDevice ^? _Just . capabilities . ix k . kind . _Binary, v) of
    (Just (valueOn', valueOff', _toggle), String txt)
      | txt == valueOn' -> Bool True
      | txt == valueOff' -> Bool False

    _ ->
      v

decodeStateUpdate :: M.HashMap DeviceId Device -> ByteString -> Maybe StateUpdate
decodeStateUpdate deviceMap stateUpdateStr =
  parseMaybe parseStateUpdate =<< decode stateUpdateStr
  where
    parseStateUpdate = withObject "StateUpdate" $ \su -> do
      device <- su .: "device"
      deviceId <- DeviceId <$> device .: "ieeeAddr"

      let
        mDevice = deviceMap ^? ix deviceId

        prepend :: T.Text -> T.Text -> T.Text
        prepend prefix key =
          if T.length prefix > 0
          then
            prefix <> "." <> key
          else
            key

        stateValues prefix = foldMapWithKey $ \k v ->
          case v of
            Object o ->
              let
                keyTxt = toText k
              in
                if keyTxt /= "device" && keyTxt /= "update" then
                  stateValues (prepend prefix $ toText k) o
                else
                  []
            _ ->
              let
                pathKey = prepend prefix $ toText k
              in
                [(pathKey, (normalizeState pathKey v mDevice))]

      pure $ StateUpdate deviceId $ stateValues "" su

denormalizeState :: T.Text -> Value -> Maybe Device -> Value
denormalizeState k v mDevice =
  case mDevice ^? _Just . capabilities . ix k . kind . _Binary of
    Just (valueOn', valueOff', _toggle) ->
      case v of
        Bool True -> String valueOn'
        Bool False -> String valueOff'
        _ -> v

    Nothing ->
      v

deltasToState :: DeviceStore -> DeltaBatch -> Value
deltasToState deviceStore (deviceId, deltas) = 
  foldl'
    (\o (propAddr, val) ->
       deltasToState' o (propAddr, denormalizeState propAddr val mDevice)
    )
    (Object KM.empty)
    deltas
  where
    mDevice = deviceStore ^? devices . ix deviceId

    deltasToState' :: Value -> (Address, Value) -> Value
    deltasToState' (Object obj) (propAddr, val) =
      case T.breakOn "." propAddr of
        (onlyAddr, "") ->
          Object $ KM.insert (fromText onlyAddr) val obj

        (firstAddr, restAddr) ->
          let
            childObj =
              fromMaybe (Object KM.empty) $ KM.lookup (fromText firstAddr) obj
          in 
            --- maybe should use KM.alterF here?
            Object $ KM.insert
              (fromText firstAddr)
              (deltasToState' childObj (T.drop 1 restAddr, val))
              obj
    -- we probably shouldn't get here but this discards any nested
    -- value, kinda not so great
    deltasToState' val' (_propAddr, _val) = val'

initAdapter
  :: TBQueue AdapterMessage
  -> TBQueue AdapterEvent
  -> MQTTClient
  -> TVar DeviceStore
  -> IO ()
initAdapter z2mIngress adapterEvents mc deviceStore = do

  -- on initialization, subscribe to default Z2M topics
  for_ ["zigbee2mqtt/bridge/devices", "zigbee2mqtt/bridge/groups"] $ \topicText ->
    for_ (mkFilter topicText) $ \topic ->
      MQTT.subscribe mc [(topic, MQTT.subOptions)] []

  go

  -- maybe don't need to resubscribe to a lot of devices, but it
  -- should be a replacement operation even if a bit inefficient. Can
  -- clean it up later to avoid resubscribing to existing device
  -- topics
  where
    go = do
      adapterMsg <- atomically $ readTBQueue z2mIngress
      case adapterMsg of
        DeviceSchemaUpdate _topic msg -> do
          let
            parsedDevices =
              case parseDevices msg of
                Left _error -> []  -- report this somehow
                Right ds -> ds

            parsedDevicesMap =
              M.fromList [ (_deviceId d, d) | d <- parsedDevices ]

          atomically $
            modifyDeviceStore' deviceStore $ devices .~ parsedDevicesMap

          for_ parsedDevices $ \device -> do
            let
              subTopicText = "zigbee2mqtt/" <> device ^. name
              getTopicText = subTopicText <> "/get"
            for_ (mkFilter subTopicText) $ \topic -> do
              MQTT.subscribe mc [(topic, MQTT.subOptions)] []
            for_ (mkTopic getTopicText) $ \topic -> do
              MQTT.publish mc topic "{\"state\": \"\"}" False

          atomically $
            writeTBQueue adapterEvents $
              AdapterDeviceEvent . InventoryChanged $ DeviceUpserted <$> parsedDevices

          -- pPrintLightBg "DO WE GET ANYTHINGE?!"

          go
        
        GroupSchemaUpdate _topic msg -> do
          let
            parsedGroups =
              case parseGroups msg of
                Left _error -> []  -- report this somehow
                Right gs -> gs

            parsedGroupsMap =
              M.fromList [ (Group._id g, g) | g <- parsedGroups ]

          atomically $
            modifyDeviceStore' deviceStore $ groups .~ parsedGroupsMap

          atomically $
            writeTBQueue adapterEvents $
              AdapterDeviceEvent . InventoryChanged $ GroupUpserted <$> parsedGroups

          go

        DeviceStateUpdate _topic msg -> do
          atomically $ do
            deviceStore' <- readTVar deviceStore

            for_ (decodeStateUpdate (deviceStore' ^. devices) msg) $ \stateUpdate -> do
              let
                deviceState' =
                  fromMaybe M.empty $
                    M.lookup (deviceId stateUpdate) (deviceStore' ^. deviceState)
                deltas =
                  calculateDeltas deviceState' (stateValues stateUpdate)
            
              modifyDeviceStore' deviceStore $ \ds ->
                ds & deviceState .~ M.insertWith
                  M.union
                  (deviceId stateUpdate)
                  (M.fromList $ stateValues stateUpdate)
                  (deviceStore' ^. deviceState)
          
              -- pTraceShowM "deltas?"
              -- pTraceShowM deltas
              -- pTraceShowM (not . null $ deltas)

              when (not . null $ deltas) $
                writeTBQueue adapterEvents $
                  AdapterDeviceEvent . StateChanged $ [(deviceId stateUpdate, deltas)]

          -- pPrintLightBg "WHAT ABOUT STTE!?"

          go


parseDevices :: ByteString -> Either String [Device]
parseDevices json = do
  values <- eitherDecode json
  parseEither (traverse parseDevice) values

  where
    parseDevice :: Value -> Parser Device
    parseDevice = withObject "Device" $ \d -> do
      name' <- d .: "friendly_name"
      deviceId <- DeviceId <$> d .: "ieee_address"
      manufacturer' <- d .:? "manufacturer"
      modelId' <- d .:? "model_id"
      mExposes <-
        d .:? "definition" >>= maybe (pure Nothing) (flip parseFieldMaybe "exposes")
      capabilities' <- parseCapabilities mExposes
      pure $ Device
        Transport.Zigbee2MQTT
        name'
        deviceId
        manufacturer'
        modelId'
        capabilities'

parseGroups :: ByteString -> Either String [Group]
parseGroups json = do
  values <- eitherDecode json
  parseEither (wither parseGroup) values

  where
    parseGroup :: Value -> Parser (Maybe Group)
    parseGroup = withObject "Group" $ \g -> do
      gName <- g .: "friendly_name"
      gId <- g .: "id"
      gDevices <- traverse parseGroupMember =<< g .: "members"
      pure $
        if (gId /= 901 && gName /= "default_bind_group") then
          Just $ Group gId gName gDevices
        else
          Nothing

    parseGroupMember :: Value -> Parser DeviceId
    parseGroupMember = withObject "GroupMember" $ \gm -> do
      -- don't care about this right now, may later on, but it's
      -- Z2M-specific and not really useful atm so ignoring for now
      -- endpoint' <- gm .: "endpoint"
      DeviceId <$> gm .: "ieee_address"
