module ExampleTaggedJson
  ( ExampleTaggedJson
  , ExampleUntaggedJson
  ) where

import Data.Aeson
import Data.Proxy
import GHC.TypeLits
import Deriving.TaggedJson
import Data.List (stripPrefix)
import Data.Maybe (fromJust)

snakeCase :: String -> String
snakeCase = camelTo2 '_'

-- Define example TaggedJSON options.

data ExampleOptions (prefix :: Symbol) (tagKey :: Maybe Symbol)

type ExampleTaggedJson prefix tagKey = GTaggedJSON (ExampleOptions prefix ('Just tagKey))

type ExampleUntaggedJson prefix = GTaggedJSON (ExampleOptions prefix 'Nothing)

exampleTaggedOptions :: KnownSymbol prefix => Proxy prefix -> Maybe Key -> TaggedOptions
exampleTaggedOptions prefix tagKey =
  defaultTaggedOptions
    { tagKey
    , fieldLabelModifier = snakeCase . fromJust . stripPrefix (symbolVal prefix)
    , constructorTagModifier = snakeCase . fromJust . stripPrefix (symbolVal prefix)
    , datatypeNameModifier = snakeCase
    }

instance (KnownSymbol prefix, KnownSymbol tagKey) => HasTaggedOptions (ExampleOptions prefix ('Just tagKey)) where
  taggedOptions = exampleTaggedOptions (Proxy @prefix) (Just . fromString . symbolVal $ Proxy @tagKey)

instance KnownSymbol prefix => HasTaggedOptions (ExampleOptions prefix 'Nothing) where
  taggedOptions = exampleTaggedOptions (Proxy @prefix) Nothing
