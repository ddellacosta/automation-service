{-# LANGUAGE TemplateHaskell #-}

module Service.Adapters.Group
  ( Group(..)
  , GroupId
  , devices
  , id
  , name
  )
where

import Control.Lens (makeFieldsNoPrefix)
import Data.Aeson (ToJSON, defaultOptions, genericToEncoding, toEncoding)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Prelude (Eq, Int, Show)
import Service.Adapters.Device (DeviceId)


type GroupId = Int

data Group = Group
  { _id :: GroupId
  , _name :: T.Text
  , _devices :: [DeviceId] -- GroupDevices
  } deriving (Eq, Generic, Show)

makeFieldsNoPrefix ''Group

instance ToJSON Group where
  toEncoding = genericToEncoding defaultOptions
