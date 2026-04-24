{-# LANGUAGE DataKinds #-}

module DerivingViaInstances (
  Tagged,
  Untagged,
) where

import Data.Aeson (camelTo2)
import Data.List (stripPrefix)
import Data.Maybe (fromJust)
import Data.Proxy
import Deriving.TaggedJson
import GHC.TypeLits

data Opts (prefix :: Symbol)
type Tagged prefix tagKey = GTaggedJSON tagKey (Opts prefix)
type Untagged prefix = GUntaggedJSON (Opts prefix)

exampleTaggedOptions :: String -> TaggedOptions
exampleTaggedOptions prefix =
  defaultTaggedOptions
    { fieldLabelModifier = snakeCase . fromJust . stripPrefix prefix
    , constructorTagModifier = snakeCase . fromJust . stripPrefix prefix
    , datatypeNameModifier = snakeCase
    , omitNothingFields = True
    }
 where
  snakeCase = camelTo2 '_'

instance (KnownSymbol prefix) => HasTaggedOptions (Opts prefix) where
  taggedOptions = exampleTaggedOptions (symbolVal $ Proxy @prefix)
