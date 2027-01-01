{-# LANGUAGE RecordWildCards #-}

module Service.Adapters.Zigbee2MQTT
 ( AdapterMessage
 , deltasToState
 , initAdapter
 , topicCallback
 )
where

-- import Text.Pretty.Simple (pPrintLightBg)
import Debug.Pretty.Simple (pTraceShowM)

import Control.Lens ((^?), (^.), (.~), (&), _Just, ix)
import Witherable (wither)
import Control.Monad (when)
import Data.Aeson (Array, Object, Value(..), (.:), (.:?), decode, eitherDecode, withObject)
import Data.Aeson.Key (fromText, toText)
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.KeyMap (foldMapWithKey)
import Data.Aeson.Types (Parser, parseEither, parseFieldMaybe, parseMaybe)
import Data.Bits ((.&.))
import Data.ByteString.Lazy (ByteString)
import Data.Foldable (foldl', for_)
import Data.Either (Either(..))
import qualified Data.HashMap.Strict as M
import qualified Data.HashSet as HashSet
import Data.HashSet (HashSet)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import qualified Data.Text as T
import Data.Traversable (for, forAccumM, traverse)
import Data.Vector (toList)
import qualified Network.MQTT.Client as MQTT
import Network.MQTT.Client (MQTTClient)
import Network.MQTT.Topic (Topic, mkFilter, mkTopic)
import Prelude (Bool(..), Eq, IO, Int, Show, String, (.), ($), (<$>), (<*>), (=<<), (>>=), (<>), (>), (==), (/=), (&&), filter, flip, fst, not, null, otherwise, pure)
import Service.Adapters.Event (AdapterEvent(..), DeviceEvent(..), InventoryChange(..))
import Service.Adapters.Capability (Access(..), Address, Capability(..), Capabilities, ItemType(..), Kind(..), NumericPreset(..), _Binary, kind)
import Service.Adapters.Device (Device(..), DeviceId(..), capabilities, name)
import Service.Adapters.DeviceStore (DeltaBatch, DeviceState, DeviceStore(..), devices, deviceState, groups, modifyDeviceStore')
import qualified Service.Adapters.Group as Group
import Service.Adapters.Group (Group(..))
import Service.Adapters.MQTT (Msg)
import Service.Adapters.Transport as Transport
import UnliftIO.STM (TBQueue, TVar, atomically, modifyTVar', newTVarIO, readTBQueue, readTVar, writeTBQueue)

type DeviceAddressPaths = M.HashMap Address [T.Text]

data Z2MState
  = Z2MState
  { deviceAddressPaths :: M.HashMap DeviceId DeviceAddressPaths
  }
  deriving (Show)

data AdapterMessage
  = DeviceSchemaUpdate Topic Msg
  | GroupSchemaUpdate Topic Msg
  | DeviceStateUpdate Topic Msg

topicCallback :: TBQueue AdapterMessage -> (Topic -> Msg -> IO ())
topicCallback z2mIngress =
  \topic msg -> do
    atomically $
      case topic of
        topic'
          | topic' == "zigbee2mqtt/bridge/devices" ->
              writeTBQueue z2mIngress $ DeviceSchemaUpdate topic msg

          | topic' == "zigbee2mqtt/bridge/groups" ->
              writeTBQueue z2mIngress $ GroupSchemaUpdate topic msg

          | otherwise ->
              writeTBQueue z2mIngress $ DeviceStateUpdate topic msg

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

--
-- encodes automation-service deltas into Z2M state updates for
-- sending via MQTT
--
deltasToState :: Z2MState -> DeviceStore -> DeltaBatch -> Value
deltasToState z2mState deviceStore (deviceId, deltas) = 
  foldl'
    (\o (propAddr, val) ->
       deltasToState' o (propAddr, denormalizeState propAddr val mDevice)
    )
    (Object KM.empty)
    deltas
  where
    mDevice = deviceStore ^? devices . ix deviceId
    deviceAddressPaths' = deviceAddressPaths z2mState

    pathsToStateObj :: [T.Text] -> Value -> Value -> Value
    pathsToStateObj [] _val stateObjectVal = stateObjectVal
    pathsToStateObj [onlyPath] val (Object stateObj') =
      Object $ KM.insert (fromText onlyPath) val stateObj'
    pathsToStateObj (firstPath:restPaths) val (Object stateObj') =
      let
        childObj =
          fromMaybe (Object KM.empty) $ KM.lookup (fromText firstPath) stateObj'
      in
        Object $ KM.insert (fromText firstPath)
          (pathsToStateObj restPaths val childObj)
          stateObj'

    pathsToStateObj _paths _val notAnObject = notAnObject

    deltasToState' :: Value -> (Address, Value) -> Value
    deltasToState' stateObjVal (propAddr, val) =
      case deviceAddressPaths' ^? ix deviceId . ix propAddr of
        Just paths ->
          pathsToStateObj paths val stateObjVal

        Nothing ->
          stateObjVal

initAdapter
  :: TBQueue AdapterMessage
  -> TBQueue AdapterEvent
  -> MQTTClient
  -> TVar DeviceStore
  -> IO ()
initAdapter z2mIngress adapterEvents mc deviceStore = do

  z2mState <- newTVarIO $ Z2MState M.empty

  -- on initialization, subscribe to default Z2M topics
  for_ ["zigbee2mqtt/bridge/devices", "zigbee2mqtt/bridge/groups"] $ \topicText ->
    for_ (mkFilter topicText) $ \topic ->
      MQTT.subscribe mc [(topic, MQTT.subOptions)] []

  go z2mState

  -- maybe don't need to resubscribe to a lot of devices, but it
  -- should be a replacement operation even if a bit inefficient. Can
  -- clean it up later to avoid resubscribing to existing device
  -- topics
  where
    go z2mState' = do
      adapterMsg <- atomically $ readTBQueue z2mIngress
      case adapterMsg of
        DeviceSchemaUpdate _topic msg -> do
          let
            parsedDevices =
              case parseDevices msg of
                Left _error -> []  -- report this somehow
                Right ds -> ds

            parsedDevicesMap =
              M.fromList [ (_deviceId d, d) | (d, _addrPaths) <- parsedDevices ]

            parsedDeviceAddressPathsMap =
              M.fromList [ (_deviceId d, addrPaths) | (d, addrPaths) <- parsedDevices ]

          atomically $ do
            modifyTVar' z2mState' (\_statePaths -> Z2MState parsedDeviceAddressPathsMap) 
            modifyDeviceStore' deviceStore $ devices .~ parsedDevicesMap

          for_ parsedDevices $ \(device, _addrPaths) -> do
            let
              subTopicText = "zigbee2mqtt/" <> device ^. name
              getTopicText = subTopicText <> "/get"
            for_ (mkFilter subTopicText) $ \topic -> do
              MQTT.subscribe mc [(topic, MQTT.subOptions)] []
            for_ (mkTopic getTopicText) $ \topic -> do
              MQTT.publish mc topic "{\"state\": \"\"}" False

          pTraceShowM parsedDeviceAddressPathsMap

          atomically $
            writeTBQueue adapterEvents $
              AdapterDeviceEvent . InventoryChanged $ DeviceUpserted . fst <$> parsedDevices

          -- pPrintLightBg "DO WE GET ANYTHINGE?!"

          go z2mState'
        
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

          go z2mState'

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

          go z2mState'

parseDevices :: ByteString -> Either String [(Device, DeviceAddressPaths)]
parseDevices json = do
  values <- eitherDecode json
  parseEither (traverse parseDevice) values

  where
    parseDevice :: Value -> Parser (Device, DeviceAddressPaths)
    parseDevice = withObject "Device" $ \d -> do
      name' <- d .: "friendly_name"
      deviceId <- DeviceId <$> d .: "ieee_address"
      manufacturer' <- d .:? "manufacturer"
      modelId' <- d .:? "model_id"
      mExposes <-
        d .:? "definition" >>= maybe (pure Nothing) (flip parseFieldMaybe "exposes")
      (addressPaths, capabilities') <- parseCapabilities mExposes
      pure $
        ( Device
            Transport.Zigbee2MQTT
            name'
            deviceId
            manufacturer'
            modelId'
            capabilities'

        , addressPaths
        )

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

parseCapability :: Value -> Parser (Address, Capability)
parseCapability = withObject "Capability" $ \c -> do
  property' <- c .: "property"
  label' <- c .: "label"
  description' <- c .:? "description"
  kind' <- c .: "type"
  kindParsed <- parseKind c kind'
  access' <- c .: "access"
  pure $
    ( property'
    , Capability
      label'
      description'
      kindParsed
      (toAccess access')
    )

  where
    reports, writeable, readable :: Int -> Bool
    reports a = 1 .&. a > 0
    writeable a = 2 .&. a > 0
    readable a = 4 .&. a > 0

    toAccess :: Int -> HashSet Access
    toAccess access =
      foldl'
      (\accessSet (accessPred, accessVal) ->
         if accessPred access
         then
           HashSet.insert accessVal accessSet
         else
           accessSet
      )
      HashSet.empty
      [(reports, Reports), (writeable, Writeable), (readable, Readable)]


attachCapabilityKind :: Value -> Capability -> Parser [(Address, Capability)]
attachCapabilityKind capObj capability =
  case capObj of 
    (Object c) -> do
      mFeatures :: Maybe Array <- c .:? "features"

      case mFeatures of
        Just features -> for (toList features) $ \c' -> do
          -- this won't handle composites in the child?
          (childAddr, childCap) <- parseCapability c'
          pure $
            ( childAddr
            , Capability
               ((_label capability) <> "-" <> (_label childCap))
               (_description capability) 
               (_kind childCap)
               (_access childCap)
            )
        Nothing -> pure $ [ ("", capability) ]

    _ -> pure [ ("", capability) ]

parseCapabilities :: Maybe Array -> Parser (DeviceAddressPaths, Capabilities)
parseCapabilities mExposes = do
  let
    capabilities' =
      case mExposes of
        Just exposes -> flip parseEither exposes $ \cs ->
          forAccumM (M.empty, M.empty) (toList cs) $ \(addrPathsAcc, capsAcc) c' -> do
            let
              cap :: Either String (Address, Capability)
              cap = parseEither parseCapability c'

              constructPath :: T.Text -> T.Text -> (T.Text, [T.Text])
              constructPath parentAddr = \case
                "" -> (parentAddr, [parentAddr])
                childAddr -> (parentAddr <> "." <> childAddr, [parentAddr, childAddr])

            case cap of
              Right (address, cap') -> do
                caps <- attachCapabilityKind c' cap'
                pure
                  (
                    foldl'
                      (\(addrPathsAcc', capsAcc') (childAddr, c) ->
                         let
                           (address', addressPaths) = constructPath address childAddr
                         in
                           ( M.insert address' addressPaths addrPathsAcc'
                           , M.insert address' c capsAcc'
                           )
                      )
                      (addrPathsAcc, capsAcc)
                      caps

                  , ()
                  )

              -- this needs to be a bit smarter and dispatch differently
              -- on a real error
              Left _errorMsg -> do
                mFeatures <- withObject "features" (\features -> features .:? "features") c'
                (addrPaths, caps) <- parseCapabilities mFeatures
                pure ((addrPaths, caps), ())

        Nothing ->
          Right ((M.empty, M.empty), [()])

  pure $ case capabilities' of
    Right ((addrPaths', capabilities''), _unit) -> (addrPaths', capabilities'')
    Left _errorMsg -> (M.empty, M.empty)

-- probably need to handle an exception here as this isn't exhaustive,
-- or make a null type or something or pick a default, but don't like
-- any of those options really
parseKind :: Object -> T.Text -> Parser Kind
parseKind capObj = \case
 "binary" -> do
   valueOn' <- capObj .: "value_on"
   valueOff' <- capObj .: "value_off"
   valueToggle' <- capObj .:? "value_toggle"
   pure $ Binary valueOn' valueOff' valueToggle'
 "composite" -> pure Composite
 "enum" -> Enum <$> capObj .: "values"
 "list" -> do
   itemType' <- capObj .: "item_type"
   lengthMin' <- capObj .:? "length_min"
   lengthMax' <- capObj .:? "length_max"
   parsedItemType <- parseItemType itemType'
   pure $ List parsedItemType lengthMin' lengthMax'
 "numeric" -> do
   unit' <- capObj .:? "unit"
   valueMax' <- capObj .:? "value_max"
   valueMin' <- capObj .:? "value_min"
   valueStep' <- capObj .:? "value_step"
   mPresets <- capObj .:? "presets"
   parsedPresets <- case mPresets of
     Just presets' -> for (toList presets') parseNumericPreset
     Nothing -> pure []
   pure $ Numeric unit' valueMax' valueMin' valueStep' parsedPresets
 "text" -> pure Text

parseItemType :: Value -> Parser ItemType
parseItemType =
  withObject "ItemType" $ \c -> do
    name' <- c .: "name"
    label' <- c .: "label"
    description' <- c .:? "description"
    kind' <- parseKind c =<< c .: "type"
    pure $
      ItemType
        name'
        label'
        description'
        kind'

parseNumericPreset :: Value -> Parser NumericPreset
parseNumericPreset =
  withObject "NumericPreset" $ \np ->
    NumericPreset
    <$> np .: "name"
    <*> np .: "value"
    <*> np .: "description"
