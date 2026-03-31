{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingVia #-}

module DerivingVia (derivingVia) where

import Data.Aeson hiding (genericToJSON, genericParseJSON)
import Data.ByteString.Lazy.Char8 qualified as BL8
import Deriving.TaggedJson
import DerivingViaInstances
import GHC.Generics (Generic)
import Data.OpenApi (ToSchema (..))

data Command
  = Forward Distance
  | Back Distance
  | Turn Turn
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON) via Tagged "" "command" Command

newtype Distance = MkDistance {distance :: Maybe Int}
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToKeyMap, ToSchema) via Untagged "" Distance

instance SchemaDetails Distance

data Turn
  = TurnLeft
  | TurnRight
  | TurnBack
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToKeyMap, ToSchema) via Tagged "Turn" "direction" Turn

instance SchemaDetails Turn

derivingVia :: IO ()
derivingVia = do
  putStrLn ""
  putStrLn "DerivingVia"
  putStrLn "--------------------------------"
  BL8.putStrLn . encode $ Forward (MkDistance (Just 10))
  BL8.putStrLn . encode $ Back (MkDistance Nothing)
  BL8.putStrLn . encode $ Turn TurnLeft
  BL8.putStrLn . encode $ Turn TurnRight
  BL8.putStrLn . encode $ Turn TurnBack

