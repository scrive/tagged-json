{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE TemplateHaskell #-}

{- | The same types as "DerivingVia", derived with Template Haskell.

Both modules read their `TaggedOptions` from `exampleTaggedOptions`, and produce
the same JSON.
-}
module TemplateHaskell (templateHaskell) where

import Data.Aeson (encode)
import Data.ByteString.Lazy.Char8 qualified as BL8
import Deriving.TaggedJson.TH
import DerivingViaInstances (exampleTaggedOptions)

-- A type has to be derived before another type can nest it, so that the
-- instances the splice relies on are already in scope.

newtype Distance = MkDistance {distance :: Maybe Int}
  deriving stock (Eq, Show)

$(deriveUntagged [DeriveToKeyMap, DeriveToJSON, DeriveFromJSON] (exampleTaggedOptions "") ''Distance)

data Turn
  = TurnLeft
  | TurnRight
  | TurnBack
  deriving stock (Eq, Show)

$(deriveTagged [DeriveToKeyMap, DeriveToJSON, DeriveFromJSON] "direction" (exampleTaggedOptions "Turn") ''Turn)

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
