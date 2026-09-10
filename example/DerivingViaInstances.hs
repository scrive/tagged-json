{-# LANGUAGE DataKinds #-}

module DerivingViaInstances (
  Tagged,
  Untagged,
  exampleTaggedOptions,
) where

import Data.Proxy
import Deriving.TaggedJson
import GHC.TypeLits

data Opts (prefix :: Symbol)
type Tagged prefix tagKey = GTagged tagKey (Opts prefix)
type Untagged prefix = GUntagged (Opts prefix)

-- | Strip @affix@ from the start of a name, then snake_case what remains.
strippedSnakeCase :: String -> NameOptions
strippedSnakeCase affix = defaultNameOptions {prefix = affix, style = SnakeCase}

exampleTaggedOptions :: String -> TaggedOptions
exampleTaggedOptions affix =
  defaultTaggedOptions
    { fieldLabel = strippedSnakeCase affix
    , constructorTag = strippedSnakeCase affix
    , datatypeName = defaultNameOptions {style = SnakeCase}
    , omitNothingFields = True
    }

instance (KnownSymbol prefix) => HasTaggedOptions (Opts prefix) where
  taggedOptions = exampleTaggedOptions (symbolVal $ Proxy @prefix)
