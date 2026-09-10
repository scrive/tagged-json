{-# LANGUAGE DataKinds #-}

module TestTaggedJson (
  Tagged,
  Untagged,
  Tagged1,
  Untagged1,
  DualPrefixTagged,
) where

import Data.Proxy
import Deriving.TaggedJson
import GHC.TypeLits

-- | Strip @affix@ from the start of a name, then snake_case what remains.
strippedSnakeCase :: String -> NameOptions
strippedSnakeCase affix = defaultNameOptions {prefix = affix, style = SnakeCase}

snakeCase :: NameOptions
snakeCase = defaultNameOptions {style = SnakeCase}

data Opts (prefix :: Symbol)
type Tagged prefix tagKey = GTagged tagKey (Opts prefix)
type Untagged prefix = GUntagged (Opts prefix)
type Tagged1 prefix tagKey = GTagged1 tagKey (Opts prefix)
type Untagged1 prefix = GUntagged1 (Opts prefix)

exampleTaggedOptions :: String -> TaggedOptions
exampleTaggedOptions affix =
  defaultTaggedOptions
    { fieldLabel = strippedSnakeCase affix
    , constructorTag = strippedSnakeCase affix
    , datatypeName = snakeCase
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
      { fieldLabel = strippedSnakeCase (symbolVal (Proxy @fp))
      , constructorTag = strippedSnakeCase (symbolVal (Proxy @cp))
      , datatypeName = snakeCase
      }

type DualPrefixTagged fp cp tag = GTagged tag (DualPrefixOptions fp cp)
