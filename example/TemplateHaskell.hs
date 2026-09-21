{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE TemplateHaskell #-}

{- | The same types as "DerivingVia", derived with Template Haskell.

Both modules read their `TaggedOptions` from `exampleTaggedOptions`, and both
produce the same JSON.
-}
module TemplateHaskell (templateHaskell) where

import Control.Monad (unless)
import Data.Aeson (FromJSON (..), encode)
import Data.ByteString.Lazy.Char8 qualified as BL8
import Deriving.TaggedJson.TH
import DerivingViaInstances (exampleTaggedOptions)

-- Derive a type before another type nests it. The splice needs the instances
-- of the nested type to be in scope already.

newtype Distance = MkDistance {distance :: Maybe Int}
  deriving stock (Eq, Show)

$(deriveUntagged [DeriveToKeyMap, DeriveToJSON] (exampleTaggedOptions "") ''Distance)

data Turn
  = TurnLeft
  | TurnRight
  | TurnBack
  deriving stock (Eq, Show)

$(deriveTagged [DeriveToKeyMap, DeriveToJSON, DeriveFromJSON] "direction" (exampleTaggedOptions "Turn") ''Turn)

-- A type keeps the derived parser and adds to it. The derivation above ends
-- the declaration group, so the expression below can read `Distance`.

instance FromJSON Distance where
  parseJSON value = do
    parsed <- $(mkUntaggedParseJSON (exampleTaggedOptions "") ''Distance) value
    unless (maybe True (> 0) (distance parsed)) $ fail "a distance must be positive"
    pure parsed

data Command
  = Forward Distance
  | Back Distance
  | Turn Turn
  deriving stock (Eq, Show)

$(deriveTagged [DeriveToJSON, DeriveFromJSON] "command" (exampleTaggedOptions "") ''Command)

templateHaskell :: IO ()
templateHaskell = do
  putStrLn ""
  putStrLn "TemplateHaskell"
  putStrLn "--------------------------------"
  BL8.putStrLn . encode $ Forward (MkDistance (Just 10))
  BL8.putStrLn . encode $ Back (MkDistance Nothing)
  BL8.putStrLn . encode $ Turn TurnLeft
  BL8.putStrLn . encode $ Turn TurnRight
  BL8.putStrLn . encode $ Turn TurnBack
