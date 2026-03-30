{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingVia #-}

module Main (main) where

import Data.Aeson
import Data.ByteString.Lazy.Char8 qualified as BL8
import Deriving.TaggedJson
import GHC.Generics (Generic)
import ExampleTaggedJson


data Command
  = Forward Distance
  | Back Distance
  | Turn Turn
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON) via Tagged "" "command" Command

newtype Distance = MkDistance { distance :: Maybe Int }
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToKeyMap) via Untagged "" Distance

data Turn 
  = TurnLeft
  | TurnRight
  | TurnBack
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToKeyMap) via Tagged "Turn" "direction" Turn

main :: IO ()
main = do
  BL8.putStrLn . encode $ Forward (MkDistance (Just 10))
  BL8.putStrLn . encode $ Back (MkDistance Nothing)
  BL8.putStrLn . encode $ Turn TurnLeft
  BL8.putStrLn . encode $ Turn TurnRight
  BL8.putStrLn . encode $ Turn TurnBack
