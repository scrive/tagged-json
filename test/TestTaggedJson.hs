{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}

module TestTaggedJson (
  -- * DerivingVia aliases
  Tagged,
  Untagged,
  Tagged1,
  Untagged1,
  DualPrefixTagged,

  -- * Options
  -- $options
  exampleTaggedOptions,
  dualPrefixOptions,
  omitNothingOptions,
  dataNameOptions,

  -- * Assertions
  testEncodeDecode,
  testToSchema,
  testNamedSchema,
) where

import Data.Aeson (FromJSON, ToJSON, eitherDecode, encode)
import Data.ByteString.Lazy (ByteString)
import Data.OpenApi (NamedSchema (..), ToSchema (..), toSchema)
import Data.OpenApi.Declare (undeclare)
import Data.Proxy
import Data.Text (Text)
import Deriving.TaggedJson
import GHC.TypeLits
import Test.Tasty.HUnit

{- $options
Both derivation strategies use these same values. The `HasTaggedOptions`
instances below feed them to @DerivingVia@, and "TestTemplateHaskell" passes
them to the Template Haskell splices.
-}

-- | Remove @affix@ from the start of a name, then convert the rest to snake_case.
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
  taggedOptions = dualPrefixOptions (symbolVal (Proxy @fp)) (symbolVal (Proxy @cp))

type DualPrefixTagged fp cp tag = GTagged tag (DualPrefixOptions fp cp)

-- | Separate prefixes for fields and for constructors.
dualPrefixOptions :: String -> String -> TaggedOptions
dualPrefixOptions fieldPrefix constructorPrefix =
  defaultTaggedOptions
    { fieldLabel = strippedSnakeCase fieldPrefix
    , constructorTag = strippedSnakeCase constructorPrefix
    , datatypeName = snakeCase
    }

-- | Only `omitNothingFields` varies. The names stay as they are.
omitNothingOptions :: Bool -> TaggedOptions
omitNothingOptions omit = defaultTaggedOptions {omitNothingFields = omit}

-- | Only the datatype name changes. The other names stay as they are.
dataNameOptions :: NameStyle -> TaggedOptions
dataNameOptions dataStyle = defaultTaggedOptions {datatypeName = defaultNameOptions {style = dataStyle}}

-- * Assertions

testEncodeDecode :: (ToJSON a, FromJSON a, Eq a, Show a) => a -> ByteString -> Assertion
testEncodeDecode value encoded = do
  eitherDecode encoded @?= Right value
  encode value @?= encoded

testToSchema :: forall a. (ToSchema a) => ByteString -> Assertion
testToSchema encoded = encode (toSchema $ Proxy @a) @?= encoded

testNamedSchema :: forall a. (ToSchema a) => Text -> Assertion
testNamedSchema expected = do
  let namedSchema = undeclare (declareNamedSchema $ Proxy @a)
  namedSchema._namedSchemaName @?= Just expected
