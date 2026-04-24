{-# LANGUAGE DataKinds #-}

module TestTaggedJson (
  Tagged,
  Untagged,
  Tagged1,
  Untagged1,
  DualPrefixTagged,
) where

import Data.Aeson (camelTo2)
import Data.List (stripPrefix)
import Data.Maybe (fromJust)
import Data.Proxy
import Deriving.TaggedJson
import GHC.TypeLits

snakeCase :: String -> String
snakeCase = camelTo2 '_'

data Opts (prefix :: Symbol)
type Tagged prefix tagKey = GTaggedJSON tagKey (Opts prefix)
type Untagged prefix = GUntaggedJSON (Opts prefix)
type Tagged1 prefix tagKey = GTaggedJSON1 tagKey (Opts prefix)
type Untagged1 prefix = GUntaggedJSON1 (Opts prefix)

exampleTaggedOptions :: String -> TaggedOptions
exampleTaggedOptions prefix =
  defaultTaggedOptions
    { fieldLabelModifier = snakeCase . fromJust . stripPrefix prefix
    , constructorTagModifier = snakeCase . fromJust . stripPrefix prefix
    , datatypeNameModifier = snakeCase
    }

instance (KnownSymbol prefix) => HasTaggedOptions (Opts prefix) where
  taggedOptions = exampleTaggedOptions (symbolVal $ Proxy @prefix)

-- Options type with separate prefixes for fields and constructors.

data DualPrefixOptions (fieldPrefix :: Symbol) (constructorPrefix :: Symbol)

instance
  (KnownSymbol fp, KnownSymbol cp) =>
  HasTaggedOptions (DualPrefixOptions fp cp)
  where
  taggedOptions =
    defaultTaggedOptions
      { fieldLabelModifier = snakeCase . fromJust . stripPrefix (symbolVal (Proxy @fp))
      , constructorTagModifier = snakeCase . fromJust . stripPrefix (symbolVal (Proxy @cp))
      , datatypeNameModifier = snakeCase
      }

type DualPrefixTagged fp cp tag = GTaggedJSON tag (DualPrefixOptions fp cp)
