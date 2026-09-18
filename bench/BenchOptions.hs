{-# LANGUAGE DataKinds #-}

{- | Options and @DerivingVia@ aliases shared by "BenchDerivingVia" and
"BenchTemplateHaskell".

The Template Haskell splices read `benchOptions` at compile time, so it has to
live in a module of its own.
-}
module BenchOptions (
  Tagged,
  Untagged,
  benchOptions,
) where

import Data.Proxy
import Deriving.TaggedJson
import GHC.TypeLits

-- | Remove @affix@ from the start of a name, then convert the rest to snake_case.
strippedSnakeCase :: String -> NameOptions
strippedSnakeCase affix = defaultNameOptions {prefix = affix, style = SnakeCase}

benchOptions :: String -> TaggedOptions
benchOptions affix =
  defaultTaggedOptions
    { fieldLabel = strippedSnakeCase affix
    , constructorTag = strippedSnakeCase affix
    , datatypeName = defaultNameOptions {style = SnakeCase}
    }

data Opts (prefix :: Symbol)
type Tagged prefix tagKey = GTagged tagKey (Opts prefix)
type Untagged prefix = GUntagged (Opts prefix)

instance (KnownSymbol prefix) => HasTaggedOptions (Opts prefix) where
  taggedOptions = benchOptions (symbolVal $ Proxy @prefix)
