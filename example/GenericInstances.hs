{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module GenericInstances (genericInstances) where

import Data.Aeson hiding (genericParseJSON, genericToJSON, omitNothingFields)
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.OpenApi (ToSchema (..))
import GHC.Generics (Generic)

import Deriving.TaggedJson

-- | Remove @affix@ from the start of a name, then convert the rest to snake_case.
strippedSnakeCase :: String -> NameOptions
strippedSnakeCase affix = defaultNameOptions {prefix = affix, style = SnakeCase}

options :: String -> TaggedOptions
options affix =
  defaultTaggedOptions
    { fieldLabel = strippedSnakeCase affix
    , constructorTag = strippedSnakeCase affix
    , datatypeName = defaultNameOptions {style = SnakeCase}
    , omitNothingFields = True
    }

data Command
  = Forward Distance
  | Back Distance
  | Turn Turn
  deriving (Eq, Show, Generic)

type TaggedCommand = GTagged "command" TaggedOptions

instance ToKeyMap Command where
  toSeries = genericToSeries @TaggedCommand (options "")
  toPairs = genericToPairs @TaggedCommand (options "")

instance ToJSON Command where
  toJSON = genericToJSON @TaggedCommand (options "")

instance FromJSON Command where
  parseJSON = genericParseJSON @TaggedCommand (options "")

instance ToSchema Command where
  declareNamedSchema = genericDeclareNamedSchema @TaggedCommand (options "")

instance SchemaDetails Command

newtype Distance = MkDistance {distance :: Maybe Int}
  deriving (Eq, Show, Generic)

type UntaggedDistance = GUntagged TaggedOptions

instance ToKeyMap Distance where
  toSeries = genericToSeries @UntaggedDistance (options "")
  toPairs = genericToPairs @UntaggedDistance (options "")

instance ToJSON Distance where
  toJSON = genericToJSON @UntaggedDistance (options "")

instance FromJSON Distance where
  parseJSON = genericParseJSON @UntaggedDistance (options "")

instance ToSchema Distance where
  declareNamedSchema = genericDeclareNamedSchema @UntaggedDistance (options "")

instance SchemaDetails Distance

data Turn
  = TurnLeft
  | TurnRight
  | TurnBack
  deriving (Eq, Show, Generic)

type TaggedTurn = GTagged "direction" TaggedOptions

instance ToKeyMap Turn where
  toSeries = genericToSeries @TaggedTurn (options "Turn")
  toPairs = genericToPairs @TaggedTurn (options "Turn")

instance ToJSON Turn where
  toJSON = genericToJSON @TaggedTurn (options "Turn")

instance FromJSON Turn where
  parseJSON = genericParseJSON @TaggedTurn (options "Turn")

instance ToSchema Turn where
  declareNamedSchema = genericDeclareNamedSchema @TaggedTurn (options "Turn")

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
