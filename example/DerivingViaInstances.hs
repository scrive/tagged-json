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

data Opts (prefix :: Symbol) (tagKey :: Maybe Symbol)
type Tagged prefix tagKey = GTaggedJSON (Opts prefix ('Just tagKey))
type Untagged prefix = GTaggedJSON (Opts prefix 'Nothing)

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

instance (KnownSymbol prefix, KnownSymbol tagKey) => HasTaggedOptions (Opts prefix ('Just tagKey)) where
  taggedOptions =
    (exampleTaggedOptions (symbolVal $ Proxy @prefix))
      { tagKey = Just (fromString . symbolVal $ Proxy @tagKey)
      }

instance (KnownSymbol prefix) => HasTaggedOptions (Opts prefix 'Nothing) where
  taggedOptions =
    (exampleTaggedOptions (symbolVal $ Proxy @prefix))
      { tagKey = Nothing
      }
