{-# LANGUAGE OverloadedStrings #-}

module GenericInstances (genericInstances) where

import Data.Aeson hiding (genericToJSON, genericParseJSON, fieldLabelModifier, constructorTagModifier, omitNothingFields)
import Data.ByteString.Lazy.Char8 qualified as BL8
import GHC.Generics (Generic)
import Data.OpenApi (ToSchema (..))

import Data.List (stripPrefix)
import Data.Maybe (fromJust)
import Deriving.TaggedJson


options :: String -> Maybe Key -> TaggedOptions
options prefix tagKey =
  defaultTaggedOptions
    { tagKey = tagKey
    , fieldLabelModifier = snakeCase . fromJust . stripPrefix prefix
    , constructorTagModifier = snakeCase . fromJust . stripPrefix prefix
    , datatypeNameModifier = snakeCase
    , omitNothingFields = True
    }
 where
  snakeCase = camelTo2 '_'

data Command
  = Forward Distance
  | Back Distance
  | Turn Turn
  deriving (Eq, Show, Generic)

instance ToKeyMap Command where
  toSeries = genericToSeries (options "" (Just "command"))
  toPairs = genericToPairs (options "" (Just "command"))

instance ToJSON Command where
  toJSON = genericToJSON (options "" (Just "command"))

instance FromJSON Command where
  parseJSON = genericParseJSON (options "" (Just "command"))

instance ToSchema Command where
  declareNamedSchema = genericDeclareNamedSchema (options "" (Just "command"))

instance SchemaDetails Command

newtype Distance = MkDistance {distance :: Maybe Int}
  deriving (Eq, Show, Generic)

instance ToKeyMap Distance where
  toSeries = genericToSeries (options "" Nothing)
  toPairs = genericToPairs (options "" Nothing)

instance ToJSON Distance where
  toJSON = genericToJSON (options "" Nothing)

instance FromJSON Distance where
  parseJSON = genericParseJSON (options "" Nothing)

instance ToSchema Distance where
  declareNamedSchema = genericDeclareNamedSchema (options "" Nothing)

instance SchemaDetails Distance

data Turn
  = TurnLeft
  | TurnRight
  | TurnBack
  deriving (Eq, Show, Generic)

instance ToKeyMap Turn where
  toSeries = genericToSeries (options "Turn" (Just "direction"))
  toPairs = genericToPairs (options "Turn" (Just "direction"))

instance ToJSON Turn where
  toJSON = genericToJSON (options "Turn" (Just "direction"))

instance FromJSON Turn where
  parseJSON = genericParseJSON (options "Turn" (Just "direction"))

instance ToSchema Turn where
  declareNamedSchema = genericDeclareNamedSchema (options "Turn" (Just "direction"))

instance SchemaDetails Turn

genericInstances :: IO ()
genericInstances = do
  putStrLn ""
  putStrLn "Generic Instances"
  putStrLn "--------------------------------"
  BL8.putStrLn . encode $ Forward (MkDistance (Just 10))
  BL8.putStrLn . encode $ Back (MkDistance Nothing)
  BL8.putStrLn . encode $ Turn TurnLeft
  BL8.putStrLn . encode $ Turn TurnRight
  BL8.putStrLn . encode $ Turn TurnBack
