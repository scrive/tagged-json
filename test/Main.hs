{-# LANGUAGE AllowAmbiguousTypes #-}

module Main where

import Control.Exception
import Data.Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy (ByteString)
import Data.ByteString.Lazy qualified as BL
import Data.Char
import Data.Int
import Data.List (isPrefixOf, sort)
import Data.OpenApi (NamedSchema (..), OpenApiItems (..), OpenApiType (..), Schema (..), ToSchema (..), toSchema)
import Data.OpenApi qualified as OpenApi
import Data.OpenApi.Declare
import Data.Proxy
import Data.Text (Text)
import Data.Word
import Deriving.TaggedJson
import Deriving.TaggedJson qualified as Tagged
import GHC.Generics
import Optics
import Test.Tasty
import Test.Tasty.HUnit
import TestTaggedJson

allTests :: TestTree
allTests =
  testGroup
    "all"
    [ toFromJsonTests
    , toSchemaTests
    , toNamedSchemaTests
    , schemaNameClashTests
    , positionalOneOfTests
    , positionalMergeTests
    , openApiValidatorTests
    , testCustomInstances
    , testOmitNothingFields
    , testOmittedField
    , testDualPrefix
    , testGeneric1
    ]

-- Define datatypes with different TaggedJSON derivations.

data Unit = MkUnit
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema) via Untagged "" Unit

instance SchemaDetails Unit where
  schemaDescription = Just "Unit type"
  schemaExample = Just MkUnit
  schemaDefault = Just MkUnit
  schemaCustomize s = s {_schemaDeprecated = Just True}

data UnitWithTag = MkUnitWithTag
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema, ToKeyMap) via Tagged "Mk" "tag" UnitWithTag

instance SchemaDetails UnitWithTag where
  schemaDescription = Just "UnitWithTag"
  schemaExample = Just MkUnitWithTag

data ObjectWithTag = ObjectWithTag {number :: Int, string :: String}
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema, ToKeyMap) via Tagged "" "tag" ObjectWithTag

instance SchemaDetails ObjectWithTag where
  schemaDescription = Just "ObjectWithTag"
  schemaExample = Just $ ObjectWithTag 123 "asdf"

data ObjectWithoutTag = ObjectWithoutTag {number :: Int, string :: String}
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema, ToKeyMap) via Untagged "" ObjectWithoutTag

instance SchemaDetails ObjectWithoutTag where
  schemaDescription = Just "ObjectWithoutTag"
  schemaExample = Just $ ObjectWithoutTag 123 "asdf"

data Variant
  = MkA
  | MkB
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema, ToKeyMap) via Tagged "Mk" "variant" Variant

instance SchemaDetails Variant where
  schemaDescription = Just "Variant type"
  schemaExample = Just MkA

data Pair = MkPair
  { ptX :: Int8
  , ptY :: Int8
  }
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema, ToKeyMap) via Untagged "pt" Pair

instance SchemaDetails Pair where
  schemaDescription = Just "Pair type"
  schemaExample = Just $ MkPair 6 9

data Triple = MkTriple
  { a :: Word8
  , b :: Word8
  , c :: Word8
  }
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema, ToKeyMap) via Untagged "" Triple

instance SchemaDetails Triple where
  schemaDescription = Just "Triple type"
  schemaExample = Just $ MkTriple 1 2 3

newtype NewtypeInline = MkNewtypeInline {unValue :: Int}
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema) via Untagged "un" NewtypeInline

instance SchemaDetails NewtypeInline where
  schemaDescription = Just "NewtypeInline"
  schemaExample = Just $ MkNewtypeInline 8

newtype NewtypeNested = MkNewtypeNestedType Triple
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema) via Untagged "" NewtypeNested

instance SchemaDetails NewtypeNested where
  schemaDescription = Just "NewtypeNested"
  schemaExample = Just . MkNewtypeNestedType $ MkTriple 1 2 3

newtype NewtypeNestedWithTag = MkNewtypeNestedWithTag Pair
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema) via Tagged "Mk" "tag" NewtypeNestedWithTag

instance SchemaDetails NewtypeNestedWithTag where
  schemaDescription = Just "NewtypeNestedWithTag"
  schemaExample = Just . MkNewtypeNestedWithTag $ MkPair 1 2

newtype NestedType = MkNestedType Pair
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema, ToKeyMap) via Tagged "Mk" "" NestedType

instance SchemaDetails NestedType where
  schemaDescription = Just "NestedType"
  schemaExample = Just $ MkNestedType (MkPair 1 2)

data ProductType = ProductType Pair Triple
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema, ToKeyMap) via Untagged "" ProductType

instance SchemaDetails ProductType where
  schemaDescription = Just "ProductType"
  schemaExample = Just $ ProductType (MkPair 1 2) (MkTriple 4 5 6)

data ProductTypeWithTag = ProductTypeWithTag Pair Triple
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema, ToKeyMap) via Tagged "" "tag" ProductTypeWithTag

instance SchemaDetails ProductTypeWithTag where
  schemaDescription = Just "ProductTypeWithTag"
  schemaExample = Just $ ProductTypeWithTag (MkPair 1 2) (MkTriple 1 2 3)

data SumType
  = SumPair Pair
  | SumPairMaybe MaybeType
  | SumNested NestedSumType
  | SumVariant Variant
  | SumUnit
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema) via Tagged "Sum" "sum_tag" SumType

instance SchemaDetails SumType where
  schemaDescription = Just "Sum type"
  schemaExample = Just SumUnit

data NestedSumType
  = NestedPair1 Pair
  | NestedPair2 Pair
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema, ToKeyMap) via Tagged "Nested" "nested_tag" NestedSumType

instance SchemaDetails NestedSumType

data SumOfProducts
  = SumProduct1 Pair Triple
  | SumProduct2 Triple Pair
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema, ToKeyMap) via Tagged "" "sum_tag" SumOfProducts

instance SchemaDetails SumOfProducts where
  schemaDescription = Just "SumOfProducts"
  schemaExample = Just $ SumProduct2 (MkTriple 1 2 3) (MkPair 1 2)

-- This creates garbage for `ToJSON` implementation, and can't strip prefixes from records in `FromJSON`
data InlineSum
  = Inline1 {unVal :: Int}
  | Inline2 {unVal :: Int}
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema, ToKeyMap) via Tagged "" "tag" InlineSum

instance SchemaDetails InlineSum where
  schemaDescription = Just "Inline Sum type"
  schemaExample = Just $ Inline1 10

-- Sum type where field prefix ("field") differs from constructor prefix ("Con").
-- Constructors ConA/ConB -> strip "Con" + snakeCase -> "a"/"b"
-- Field fieldVal         -> strip "field" + snakeCase -> "val"
data DualPrefixSum
  = ConA {fieldVal :: Int}
  | ConB {fieldVal :: Int}
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON) via DualPrefixTagged "field" "Con" "type" DualPrefixSum

data MaybeType = MkMaybeType
  { maybeLow :: Maybe Int
  , maybeHigh :: Maybe Int
  }
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema, ToKeyMap) via Untagged "maybe" MaybeType

instance SchemaDetails MaybeType where
  schemaDescription = Just "Maybe type"
  schemaExample = Just $ MkMaybeType (Just 0) Nothing

-- * Polymorphic-field test types

-- | Newtype wrapper with a named field.
newtype WrapperNamed a = WrapperNamed {wnInner :: a}
  deriving stock (Eq, Show, Generic1)
  deriving (ToJSON, FromJSON, ToSchema) via Untagged1 "wn" WrapperNamed a

instance SchemaDetails (WrapperNamed a) where
  schemaDescription = Just "WrapperNamed"

-- | Product type with a type-parameter field and a concrete field.
data NamedParam a = NamedParam
  { npInner :: a
  , npFixed :: Int
  }
  deriving stock (Eq, Show, Generic1)
  deriving (ToJSON, FromJSON, ToSchema) via Untagged1 "np" NamedParam a

instance SchemaDetails (NamedParam a) where
  schemaDescription = Just "NamedParam"

{- | Sum type where all constructors carry the type parameter.
Uses empty field/constructor prefix so the snakeCase of the constructor
name becomes the tag value (e.g. SumParamA -> "sum_param_a").
-}
data SumParam a
  = SumParamA {sumParamInner :: a}
  | SumParamB {sumParamInner :: a}
  deriving stock (Eq, Show, Generic1)
  deriving (ToJSON, FromJSON, ToSchema) via Tagged1 "" "tag" SumParam a

instance SchemaDetails (SumParam a) where
  schemaDescription = Just "SumParam"

-- | Type with a 'Maybe a' field.
newtype WithMaybeParam a = WithMaybeParam {wmpVal :: Maybe a}
  deriving stock (Eq, Show, Generic1)
  deriving (ToJSON, FromJSON, ToSchema) via Untagged1 "wmp" WithMaybeParam a

instance SchemaDetails (WithMaybeParam a) where
  schemaDescription = Just "WithMaybeParam"

-- | Generic1 tests.
testGeneric1 :: TestTree
testGeneric1 =
  testGroup
    "Generic1 tests"
    [ testCase "WrapperNamed Int roundtrip" $
        testEncodeDecode (WrapperNamed (42 :: Int)) "{\"inner\":42}"
    , testCase "WrapperNamed (Maybe Int) roundtrip" $ do
        testEncodeDecode (WrapperNamed (Just (7 :: Int))) "{\"inner\":7}"
        testEncodeDecode (WrapperNamed (Nothing :: Maybe Int)) "{\"inner\":null}"
    , testCase "NamedParam Int roundtrip" $
        testEncodeDecode (NamedParam (5 :: Int) 99) "{\"inner\":5,\"fixed\":99}"
    , testCase "SumParam Int - SumParamA roundtrip" $
        testEncodeDecode (SumParamA (123 :: Int)) "{\"tag\":\"sum_param_a\",\"sum_param_inner\":123}"
    , testCase "SumParam Int - SumParamB roundtrip" $
        testEncodeDecode (SumParamB (7 :: Int)) "{\"tag\":\"sum_param_b\",\"sum_param_inner\":7}"
    , testCase "WithMaybeParam Int - present" $
        testEncodeDecode (WithMaybeParam (Just (1 :: Int))) "{\"val\":1}"
    , testCase "WithMaybeParam Int - absent" $
        testEncodeDecode (WithMaybeParam (Nothing :: Maybe Int)) "{\"val\":null}"
    , testCase "WrapperNamed schema" $
        testToSchema @(WrapperNamed Int)
          "{\"description\":\"WrapperNamed\",\"properties\":{\"inner\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"}},\"required\":[\"inner\"],\"title\":\"wrapper_named\",\"type\":\"object\"}"
    , testCase "NamedParam schema" $
        testToSchema @(NamedParam Int)
          "{\"description\":\"NamedParam\",\"properties\":{\"fixed\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"},\"inner\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"}},\"required\":[\"inner\",\"fixed\"],\"title\":\"named_param\",\"type\":\"object\"}"
    , testCase "SumParam schema" $
        testToSchema @(SumParam Int)
          "{\"description\":\"SumParam\",\"discriminator\":{\"mapping\":{\"sum_param_a\":\"#/components/schemas/sum_param.sum_param_a\",\"sum_param_b\":\"#/components/schemas/sum_param.sum_param_b\"},\"propertyName\":\"tag\"},\"oneOf\":[{\"$ref\":\"#/components/schemas/sum_param.sum_param_a\"},{\"$ref\":\"#/components/schemas/sum_param.sum_param_b\"}],\"title\":\"sum_param\",\"type\":\"object\"}"
    , testCase "WithMaybeParam schema" $
        testToSchema @(WithMaybeParam Int)
          "{\"description\":\"WithMaybeParam\",\"properties\":{\"val\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"}},\"title\":\"with_maybe_param\",\"type\":\"object\"}"
    ]

toFromJsonTests :: TestTree
toFromJsonTests =
  testGroup
    "ToJSON, FromJSON Tests"
    [ testCase "Unit" $
        testEncodeDecode MkUnit "{}"
    , testCase "UnitWithTag" $
        testEncodeDecode MkUnitWithTag "{\"tag\":\"unit_with_tag\"}"
    , testCase "ObjectWithTag" $
        testEncodeDecode (ObjectWithTag 123 "asdf") "{\"tag\":\"object_with_tag\",\"number\":123,\"string\":\"asdf\"}"
    , testCase "ObjectWithoutTag" $
        testEncodeDecode (ObjectWithoutTag 123 "asdf") "{\"number\":123,\"string\":\"asdf\"}"
    , testCase "Variant" $ do
        testEncodeDecode MkA "{\"variant\":\"a\"}"
        testEncodeDecode MkB "{\"variant\":\"b\"}"
    , testCase "Pair" $
        testEncodeDecode (MkPair 5 6) "{\"x\":5,\"y\":6}"
    , testCase "Triple" $
        testEncodeDecode (MkTriple 3 2 1) "{\"a\":3,\"b\":2,\"c\":1}"
    , testCase "NewtypeInline" $
        testEncodeDecode (MkNewtypeInline 5) "{\"value\":5}"
    , testCase "NewtypeNested" $
        testEncodeDecode (MkNewtypeNestedType $ MkTriple 1 2 3) "{\"a\":1,\"b\":2,\"c\":3}"
    , testCase "NewtypeNestedWithTag" $
        testEncodeDecode (MkNewtypeNestedWithTag $ MkPair 1 2) "{\"tag\":\"newtype_nested_with_tag\",\"x\":1,\"y\":2}"
    , testCase "NestedType" $
        testEncodeDecode (MkNestedType (MkPair 5 6)) "{\"\":\"nested_type\",\"x\":5,\"y\":6}"
    , testCase "ProductType" $
        testEncodeDecode (ProductType (MkPair 5 6) (MkTriple 3 2 1)) "{\"x\":5,\"y\":6,\"a\":3,\"b\":2,\"c\":1}"
    , testCase "ProductTypeWithTag" $
        testEncodeDecode (ProductTypeWithTag (MkPair 5 6) (MkTriple 3 2 1)) "{\"tag\":\"product_type_with_tag\",\"x\":5,\"y\":6,\"a\":3,\"b\":2,\"c\":1}"
    , testCase "SumType" $ do
        testEncodeDecode (SumPair $ MkPair 1 2) "{\"sum_tag\":\"pair\",\"x\":1,\"y\":2}"
        testEncodeDecode (SumNested $ NestedPair1 $ MkPair 3 4) "{\"sum_tag\":\"nested\",\"nested_tag\":\"pair1\",\"x\":3,\"y\":4}"
        testEncodeDecode (SumVariant MkA) "{\"sum_tag\":\"variant\",\"variant\":\"a\"}"
        testEncodeDecode SumUnit "{\"sum_tag\":\"unit\"}"
    , testCase "NestedSumType" $ do
        testEncodeDecode (NestedPair1 (MkPair 1 2)) "{\"nested_tag\":\"pair1\",\"x\":1,\"y\":2}"
        testEncodeDecode (NestedPair2 (MkPair 3 4)) "{\"nested_tag\":\"pair2\",\"x\":3,\"y\":4}"
    , testCase "SumOfProducts" $ do
        testEncodeDecode (SumProduct1 (MkPair 5 6) (MkTriple 3 2 1)) "{\"sum_tag\":\"sum_product1\",\"x\":5,\"y\":6,\"a\":3,\"b\":2,\"c\":1}"
        testEncodeDecode (SumProduct2 (MkTriple 3 2 1) (MkPair 5 6)) "{\"sum_tag\":\"sum_product2\",\"a\":3,\"b\":2,\"c\":1,\"x\":5,\"y\":6}"
    , testCase "InlineSum" $ do
        -- TODO: when this works, use `testEncodeDecode`
        testEncodeDecode (Inline2 5) "{\"tag\":\"inline2\",\"un_val\":5}"
    , testCase "Maybe" $ do
        decode "{}" @?= Just (MkMaybeType Nothing Nothing)
        decode "{\"high\":123}" @?= Just (MkMaybeType Nothing (Just 123))
        decode "{\"low\":null,\"high\":123}" @?= Just (MkMaybeType Nothing (Just 123))
    , testCase "Sum Failures" $ do
        eitherDecode @SumType "{\"sum_tag\":\"non-existent\"}"
          @?= Left "Error in $: encountered tag \"sum_tag\" with value \"non-existent\"; expected one of: \"pair\", \"pair_maybe\", \"nested\", \"variant\", \"unit\""
        eitherDecode @SumType "{\"sum_tag\":\"nested\",\"nested_tag\":\"non-existent\",\"x\":3}"
          @?= Left "Error in $: encountered tag \"nested_tag\" with value \"non-existent\"; expected one of: \"pair1\", \"pair2\""
    ]

toSchemaTests :: TestTree
toSchemaTests =
  testGroup
    "ToSchema Tests"
    [ testCase "Unit" $
        testToSchema @Unit "{\"default\":{},\"deprecated\":true,\"description\":\"Unit type\",\"example\":{},\"title\":\"unit\",\"type\":\"object\"}"
    , testCase "UnitWithTag" $
        testToSchema @UnitWithTag "{\"description\":\"UnitWithTag\",\"example\":{\"tag\":\"unit_with_tag\"},\"properties\":{\"tag\":{\"enum\":[\"unit_with_tag\"],\"type\":\"string\"}},\"required\":[\"tag\"],\"title\":\"unit_with_tag\",\"type\":\"object\"}"
    , testCase "ObjectWithTag" $
        testToSchema @ObjectWithTag "{\"description\":\"ObjectWithTag\",\"example\":{\"number\":123,\"string\":\"asdf\",\"tag\":\"object_with_tag\"},\"properties\":{\"number\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"},\"string\":{\"type\":\"string\"},\"tag\":{\"enum\":[\"object_with_tag\"],\"type\":\"string\"}},\"required\":[\"tag\",\"number\",\"string\"],\"title\":\"object_with_tag\",\"type\":\"object\"}"
    , testCase "ObjectWithoutTag" $
        testToSchema @ObjectWithoutTag "{\"description\":\"ObjectWithoutTag\",\"example\":{\"number\":123,\"string\":\"asdf\"},\"properties\":{\"number\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"},\"string\":{\"type\":\"string\"}},\"required\":[\"number\",\"string\"],\"title\":\"object_without_tag\",\"type\":\"object\"}"
    , testCase "Variant" $
        testToSchema @Variant "{\"description\":\"Variant type\",\"discriminator\":{\"mapping\":{\"a\":\"#/components/schemas/variant.a\",\"b\":\"#/components/schemas/variant.b\"},\"propertyName\":\"variant\"},\"example\":{\"variant\":\"a\"},\"oneOf\":[{\"$ref\":\"#/components/schemas/variant.a\"},{\"$ref\":\"#/components/schemas/variant.b\"}],\"title\":\"variant\",\"type\":\"object\"}"
    , testCase "Pair" $
        testToSchema @Pair "{\"description\":\"Pair type\",\"example\":{\"x\":6,\"y\":9},\"properties\":{\"x\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"},\"y\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"}},\"required\":[\"x\",\"y\"],\"title\":\"pair\",\"type\":\"object\"}"
    , testCase "Triple" $
        testToSchema @Triple "{\"description\":\"Triple type\",\"example\":{\"a\":1,\"b\":2,\"c\":3},\"properties\":{\"a\":{\"maximum\":255,\"minimum\":0,\"type\":\"integer\"},\"b\":{\"maximum\":255,\"minimum\":0,\"type\":\"integer\"},\"c\":{\"maximum\":255,\"minimum\":0,\"type\":\"integer\"}},\"required\":[\"a\",\"b\",\"c\"],\"title\":\"triple\",\"type\":\"object\"}"
    , testCase "NewtypeInline" $
        testToSchema @NewtypeInline "{\"description\":\"NewtypeInline\",\"example\":{\"value\":8},\"properties\":{\"value\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"}},\"required\":[\"value\"],\"title\":\"newtype_inline\",\"type\":\"object\"}"
    , testCase "NewtypeNested" $
        testToSchema @NewtypeNested "{\"description\":\"NewtypeNested\",\"example\":{\"a\":1,\"b\":2,\"c\":3},\"properties\":{\"a\":{\"maximum\":255,\"minimum\":0,\"type\":\"integer\"},\"b\":{\"maximum\":255,\"minimum\":0,\"type\":\"integer\"},\"c\":{\"maximum\":255,\"minimum\":0,\"type\":\"integer\"}},\"required\":[\"a\",\"b\",\"c\"],\"title\":\"newtype_nested\",\"type\":\"object\"}"
    , testCase "NewtypeNestedWithTag" $
        testToSchema @NewtypeNestedWithTag "{\"description\":\"NewtypeNestedWithTag\",\"example\":{\"tag\":\"newtype_nested_with_tag\",\"x\":1,\"y\":2},\"properties\":{\"tag\":{\"enum\":[\"newtype_nested_with_tag\"],\"type\":\"string\"},\"x\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"},\"y\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"}},\"required\":[\"tag\",\"x\",\"y\"],\"title\":\"newtype_nested_with_tag\",\"type\":\"object\"}"
    , testCase "NestedType" $
        testToSchema @NestedType "{\"description\":\"NestedType\",\"example\":{\"\":\"nested_type\",\"x\":1,\"y\":2},\"properties\":{\"\":{\"enum\":[\"nested_type\"],\"type\":\"string\"},\"x\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"},\"y\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"}},\"required\":[\"\",\"x\",\"y\"],\"title\":\"nested_type\",\"type\":\"object\"}"
    , testCase "ProductType" $
        testToSchema @ProductType "{\"description\":\"ProductType\",\"example\":{\"a\":4,\"b\":5,\"c\":6,\"x\":1,\"y\":2},\"properties\":{\"a\":{\"maximum\":255,\"minimum\":0,\"type\":\"integer\"},\"b\":{\"maximum\":255,\"minimum\":0,\"type\":\"integer\"},\"c\":{\"maximum\":255,\"minimum\":0,\"type\":\"integer\"},\"x\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"},\"y\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"}},\"required\":[\"x\",\"y\",\"a\",\"b\",\"c\"],\"title\":\"product_type\",\"type\":\"object\"}"
    , testCase "ProductTypeWithTag" $
        testToSchema @ProductTypeWithTag "{\"description\":\"ProductTypeWithTag\",\"example\":{\"a\":1,\"b\":2,\"c\":3,\"tag\":\"product_type_with_tag\",\"x\":1,\"y\":2},\"properties\":{\"a\":{\"maximum\":255,\"minimum\":0,\"type\":\"integer\"},\"b\":{\"maximum\":255,\"minimum\":0,\"type\":\"integer\"},\"c\":{\"maximum\":255,\"minimum\":0,\"type\":\"integer\"},\"tag\":{\"enum\":[\"product_type_with_tag\"],\"type\":\"string\"},\"x\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"},\"y\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"}},\"required\":[\"tag\",\"x\",\"y\",\"a\",\"b\",\"c\"],\"title\":\"product_type_with_tag\",\"type\":\"object\"}"
    , testCase "SumType" $
        testToSchema @SumType "{\"description\":\"Sum type\",\"discriminator\":{\"mapping\":{\"nested\":\"#/components/schemas/sum_type.nested\",\"pair\":\"#/components/schemas/sum_type.pair\",\"pair_maybe\":\"#/components/schemas/sum_type.pair_maybe\",\"unit\":\"#/components/schemas/sum_type.unit\",\"variant\":\"#/components/schemas/sum_type.variant\"},\"propertyName\":\"sum_tag\"},\"example\":{\"sum_tag\":\"unit\"},\"oneOf\":[{\"$ref\":\"#/components/schemas/sum_type.pair\"},{\"$ref\":\"#/components/schemas/sum_type.pair_maybe\"},{\"$ref\":\"#/components/schemas/sum_type.nested\"},{\"$ref\":\"#/components/schemas/sum_type.variant\"},{\"$ref\":\"#/components/schemas/sum_type.unit\"}],\"title\":\"sum_type\",\"type\":\"object\"}"
    , testCase "SumType definitions" $
        testDefinitions @SumType "{\"sum_type\":{\"description\":\"Sum type\",\"discriminator\":{\"mapping\":{\"nested\":\"#/components/schemas/sum_type.nested\",\"pair\":\"#/components/schemas/sum_type.pair\",\"pair_maybe\":\"#/components/schemas/sum_type.pair_maybe\",\"unit\":\"#/components/schemas/sum_type.unit\",\"variant\":\"#/components/schemas/sum_type.variant\"},\"propertyName\":\"sum_tag\"},\"example\":{\"sum_tag\":\"unit\"},\"oneOf\":[{\"$ref\":\"#/components/schemas/sum_type.pair\"},{\"$ref\":\"#/components/schemas/sum_type.pair_maybe\"},{\"$ref\":\"#/components/schemas/sum_type.nested\"},{\"$ref\":\"#/components/schemas/sum_type.variant\"},{\"$ref\":\"#/components/schemas/sum_type.unit\"}],\"title\":\"sum_type\",\"type\":\"object\"},\"nested_sum_type.pair1\":{\"description\":\"Pair type\",\"example\":{\"nested_tag\":\"pair1\",\"x\":6,\"y\":9},\"properties\":{\"nested_tag\":{\"enum\":[\"pair1\"],\"type\":\"string\"},\"x\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"},\"y\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"}},\"required\":[\"nested_tag\",\"x\",\"y\"],\"title\":\"pair1\",\"type\":\"object\"},\"nested_sum_type.pair2\":{\"description\":\"Pair type\",\"example\":{\"nested_tag\":\"pair2\",\"x\":6,\"y\":9},\"properties\":{\"nested_tag\":{\"enum\":[\"pair2\"],\"type\":\"string\"},\"x\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"},\"y\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"}},\"required\":[\"nested_tag\",\"x\",\"y\"],\"title\":\"pair2\",\"type\":\"object\"},\"variant.a\":{\"properties\":{\"variant\":{\"enum\":[\"a\"],\"type\":\"string\"}},\"required\":[\"variant\"],\"title\":\"a\",\"type\":\"object\"},\"variant.b\":{\"properties\":{\"variant\":{\"enum\":[\"b\"],\"type\":\"string\"}},\"required\":[\"variant\"],\"title\":\"b\",\"type\":\"object\"},\"sum_type.pair\":{\"description\":\"Pair type\",\"example\":{\"sum_tag\":\"pair\",\"x\":6,\"y\":9},\"properties\":{\"sum_tag\":{\"enum\":[\"pair\"],\"type\":\"string\"},\"x\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"},\"y\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"}},\"required\":[\"sum_tag\",\"x\",\"y\"],\"title\":\"pair\",\"type\":\"object\"},\"sum_type.pair_maybe\":{\"description\":\"Maybe type\",\"example\":{\"high\":null,\"low\":0,\"sum_tag\":\"pair_maybe\"},\"properties\":{\"high\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"},\"low\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"},\"sum_tag\":{\"enum\":[\"pair_maybe\"],\"type\":\"string\"}},\"required\":[\"sum_tag\"],\"title\":\"pair_maybe\",\"type\":\"object\"},\"sum_type.nested\":{\"discriminator\":{\"mapping\":{\"pair1\":\"#/components/schemas/nested_sum_type.pair1\",\"pair2\":\"#/components/schemas/nested_sum_type.pair2\"},\"propertyName\":\"nested_tag\"},\"oneOf\":[{\"$ref\":\"#/components/schemas/nested_sum_type.pair1\"},{\"$ref\":\"#/components/schemas/nested_sum_type.pair2\"}],\"properties\":{\"sum_tag\":{\"enum\":[\"nested\"],\"type\":\"string\"}},\"required\":[\"sum_tag\"],\"title\":\"nested\",\"type\":\"object\"},\"sum_type.variant\":{\"description\":\"Variant type\",\"discriminator\":{\"mapping\":{\"a\":\"#/components/schemas/variant.a\",\"b\":\"#/components/schemas/variant.b\"},\"propertyName\":\"variant\"},\"example\":{\"sum_tag\":\"variant\",\"variant\":\"a\"},\"oneOf\":[{\"$ref\":\"#/components/schemas/variant.a\"},{\"$ref\":\"#/components/schemas/variant.b\"}],\"properties\":{\"sum_tag\":{\"enum\":[\"variant\"],\"type\":\"string\"}},\"required\":[\"sum_tag\"],\"title\":\"variant\",\"type\":\"object\"},\"sum_type.unit\":{\"properties\":{\"sum_tag\":{\"enum\":[\"unit\"],\"type\":\"string\"}},\"required\":[\"sum_tag\"],\"title\":\"unit\",\"type\":\"object\"}}"
    , testCase "NestedSumType" $
        testToSchema @NestedSumType "{\"discriminator\":{\"mapping\":{\"pair1\":\"#/components/schemas/nested_sum_type.pair1\",\"pair2\":\"#/components/schemas/nested_sum_type.pair2\"},\"propertyName\":\"nested_tag\"},\"oneOf\":[{\"$ref\":\"#/components/schemas/nested_sum_type.pair1\"},{\"$ref\":\"#/components/schemas/nested_sum_type.pair2\"}],\"title\":\"nested_sum_type\",\"type\":\"object\"}"
    , testCase "SumOfProducts" $
        testToSchema @SumOfProducts "{\"description\":\"SumOfProducts\",\"discriminator\":{\"mapping\":{\"sum_product1\":\"#/components/schemas/sum_of_products.sum_product1\",\"sum_product2\":\"#/components/schemas/sum_of_products.sum_product2\"},\"propertyName\":\"sum_tag\"},\"example\":{\"a\":1,\"b\":2,\"c\":3,\"sum_tag\":\"sum_product2\",\"x\":1,\"y\":2},\"oneOf\":[{\"$ref\":\"#/components/schemas/sum_of_products.sum_product1\"},{\"$ref\":\"#/components/schemas/sum_of_products.sum_product2\"}],\"title\":\"sum_of_products\",\"type\":\"object\"}"
    , testCase "InlineSum" $
        testToSchema @InlineSum "{\"description\":\"Inline Sum type\",\"discriminator\":{\"mapping\":{\"inline1\":\"#/components/schemas/inline_sum.inline1\",\"inline2\":\"#/components/schemas/inline_sum.inline2\"},\"propertyName\":\"tag\"},\"example\":{\"tag\":\"inline1\",\"un_val\":10},\"oneOf\":[{\"$ref\":\"#/components/schemas/inline_sum.inline1\"},{\"$ref\":\"#/components/schemas/inline_sum.inline2\"}],\"title\":\"inline_sum\",\"type\":\"object\"}"
    , testCase "MaybeType" $
        testToSchema @MaybeType "{\"description\":\"Maybe type\",\"example\":{\"high\":null,\"low\":0},\"properties\":{\"high\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"},\"low\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"}},\"title\":\"maybe_type\",\"type\":\"object\"}"
    ]

-- Testing datatypeNameModifier and schemaName

data WithNameModifierOption (bool :: Bool)

instance HasTaggedOptions (WithNameModifierOption 'True) where
  taggedOptions = defaultTaggedOptions {Tagged.datatypeNameModifier = fmap toLower}

instance HasTaggedOptions (WithNameModifierOption 'False) where
  taggedOptions = defaultTaggedOptions {Tagged.datatypeNameModifier = id}

type WithNameModifierTaggedJSON bool = GUntagged (WithNameModifierOption bool)

newtype UnmodifiedSchemaName = UnmodifiedSchemaName {a :: Int}
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema) via WithNameModifierTaggedJSON 'False UnmodifiedSchemaName

instance SchemaDetails UnmodifiedSchemaName

newtype ModifiedSchemaName = ModifiedSchemaName {a :: Int}
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema) via WithNameModifierTaggedJSON 'True ModifiedSchemaName

instance SchemaDetails ModifiedSchemaName

newtype SetSchemaName = SetSchemaName {a :: Int}
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema) via WithNameModifierTaggedJSON 'True SetSchemaName

instance SchemaDetails SetSchemaName where
  schemaName = Just "NewSchemaName"

toNamedSchemaTests :: TestTree
toNamedSchemaTests =
  testGroup
    "NamedSchema Tests"
    [ testCase "UnmodifiedSchemaName" $
        testNamedSchema @UnmodifiedSchemaName "UnmodifiedSchemaName"
    , testCase "ModifiedSchemaName" $
        testNamedSchema @ModifiedSchemaName "modifiedschemaname"
    , testCase "SetSchemaName" $
        testNamedSchema @SetSchemaName "NewSchemaName"
    ]

-- Testing schema name clashes

newtype ClashA = ClashA {a :: Int}
  deriving stock (Generic)
  deriving (ToJSON, ToSchema) via Untagged "" ClashA

instance SchemaDetails ClashA where
  schemaName = Just "clash"

newtype ClashB = ClashB {b :: Bool}
  deriving stock (Generic)
  deriving (ToJSON, ToSchema) via Untagged "" ClashB

instance SchemaDetails ClashB where
  schemaName = Just "clash"

data WithClash = WithClash {first :: ClashA, second :: ClashB}
  deriving stock (Generic)
  deriving (ToJSON, ToSchema) via Untagged "" WithClash

instance SchemaDetails WithClash

data SameTypeTwice = SameTypeTwice {one :: ClashA, two :: Maybe ClashA}
  deriving stock (Generic)
  deriving (ToJSON, ToSchema) via Untagged "" SameTypeTwice

instance SchemaDetails SameTypeTwice

data Chain = End | Link ChainLink
  deriving stock (Generic)
  deriving (ToJSON, ToSchema) via Tagged "" "tag" Chain

instance SchemaDetails Chain

data ChainLink = ChainLink {value :: Int, rest :: Chain}
  deriving stock (Generic)
  deriving (ToJSON, ToKeyMap, ToSchema) via Untagged "" ChainLink

instance SchemaDetails ChainLink

newtype VariantA = VariantA {a :: Int}
  deriving stock (Generic)
  deriving (ToJSON, ToSchema) via Untagged "" VariantA

instance SchemaDetails VariantA where
  schemaName = Just "variant.a"

data WithBranchClash = WithBranchClash {variantA :: VariantA, variant :: Variant}
  deriving stock (Generic)
  deriving (ToJSON, ToSchema) via Untagged "" WithBranchClash

instance SchemaDetails WithBranchClash

data ChainAndLink = ChainAndLink {chain :: Chain, link :: ChainLink}
  deriving stock (Generic)
  deriving (ToJSON, ToSchema) via Untagged "" ChainAndLink

instance SchemaDetails ChainAndLink

data BranchNameOption

instance HasTaggedOptions BranchNameOption where
  taggedOptions = defaultTaggedOptions {Tagged.constructorTagModifier = branchTagModifier}
   where
    branchTagModifier = \case
      "APlus" -> "a+"
      "ASpace" -> "a "
      "Accented" -> "caf\233"
      other -> other

data DuplicateBranchNames = APlus | ASpace
  deriving stock (Generic)
  deriving (ToJSON, ToSchema) via GTagged "tag" BranchNameOption DuplicateBranchNames

instance SchemaDetails DuplicateBranchNames

data NonAsciiTag = Accented | Plain
  deriving stock (Generic)
  deriving (ToJSON, ToSchema) via GTagged "tag" BranchNameOption NonAsciiTag

instance SchemaDetails NonAsciiTag

data UntaggedBranch = Untagged1 | Untagged2
  deriving stock (Generic)
  deriving (ToJSON, ToSchema) via Tagged "" "tag" UntaggedBranch

instance SchemaDetails UntaggedBranch where
  schemaCustomize = over (#oneOf % _Just) $ \case
    OpenApi.Inline branch : branches -> OpenApi.Inline (removeTag branch) : branches
    branches -> branches
   where
    removeTag branch =
      branch
        & #title .~ Nothing
        & #properties %~ fmap (const (OpenApi.Ref (OpenApi.Reference "tag")))

newtype Outer = Outer {inner :: Inner}
  deriving stock (Generic)
  deriving (ToJSON, ToSchema) via Untagged "" Outer

instance SchemaDetails Outer

newtype Inner = Inner [Outer]
  deriving newtype (ToJSON)

instance ToSchema Inner where
  declareNamedSchema _ = do
    outer <- OpenApi.declareSchemaRef (Proxy @Outer)
    pure $ NamedSchema (Just "inner") $ mempty & #type ?~ OpenApiArray & #items ?~ OpenApiItemsObject outer

data TwoSums = TwoSums NestedSumType Variant
  deriving stock (Generic)
  deriving (ToJSON, ToSchema) via Untagged "" TwoSums

instance SchemaDetails TwoSums

data SumAndProduct = SumAndProduct NestedSumType Triple
  deriving stock (Generic)
  deriving (ToJSON, ToSchema) via Untagged "" SumAndProduct

instance SchemaDetails SumAndProduct

-- Positional arguments with hand-written schemas, to test how productSchema merges them

objectWith :: Key.Key -> Schema
objectWith key =
  case fromJSON $ object ["type" .= ("object" :: Text), "properties" .= object [key .= object ["type" .= ("integer" :: Text)]], "required" .= [key]] of
    Success schema -> schema
    Error message -> error message

constraint :: Text -> OpenApi.Referenced Schema
constraint description = OpenApi.Inline $ mempty & #description ?~ description

newtype MergeA = MergeA {a :: Int}
  deriving stock (Generic)
  deriving (ToJSON, ToKeyMap) via Untagged "" MergeA

instance ToSchema MergeA where
  declareNamedSchema _ =
    pure . NamedSchema Nothing $
      objectWith "a"
        & #allOf ?~ [constraint "allOf a"]
        & #anyOf ?~ [constraint "anyOf a"]
        & #not ?~ constraint "not a"
        & #example ?~ object ["a" .= (1 :: Int)]

newtype MergeB = MergeB {b :: Int}
  deriving stock (Generic)
  deriving (ToJSON, ToKeyMap) via Untagged "" MergeB

instance ToSchema MergeB where
  declareNamedSchema _ =
    pure . NamedSchema Nothing $
      objectWith "b"
        & #allOf ?~ [constraint "allOf b"]
        & #anyOf ?~ [constraint "anyOf b"]
        & #not ?~ constraint "not b"
        & #example ?~ object ["b" .= (2 :: Int)]

data Merged = Merged MergeA MergeB | NotMerged
  deriving stock (Generic)
  deriving (ToJSON, ToSchema) via Tagged "" "tag" Merged

instance SchemaDetails Merged

-- | An example from only one of the arguments is dropped.
data HalfExample = HalfExample MergeA WithAdditional | NoExample
  deriving stock (Generic)
  deriving (ToJSON, ToSchema) via Tagged "" "tag" HalfExample

instance SchemaDetails HalfExample

newtype WithAdditional = WithAdditional {c :: Int}
  deriving stock (Generic)
  deriving (ToJSON, ToKeyMap) via Untagged "" WithAdditional

instance ToSchema WithAdditional where
  declareNamedSchema _ = pure . NamedSchema Nothing $ objectWith "c" & #additionalProperties ?~ OpenApi.AdditionalPropertiesAllowed False

newtype WithOtherAdditional = WithOtherAdditional {d :: Int}
  deriving stock (Generic)
  deriving (ToJSON, ToKeyMap) via Untagged "" WithOtherAdditional

instance ToSchema WithOtherAdditional where
  declareNamedSchema _ = pure . NamedSchema Nothing $ objectWith "d" & #additionalProperties ?~ OpenApi.AdditionalPropertiesAllowed True

data AdditionalClash = AdditionalClash WithAdditional WithOtherAdditional
  deriving stock (Generic)
  deriving (ToJSON, ToSchema) via Untagged "" AdditionalClash

instance SchemaDetails AdditionalClash

data SameAdditional = SameAdditional WithAdditional WithAdditional
  deriving stock (Generic)
  deriving (ToJSON, ToSchema) via Untagged "" SameAdditional

instance SchemaDetails SameAdditional

positionalMergeTests :: TestTree
positionalMergeTests =
  testGroup
    "Merging positional arguments"
    [ testCase "allOf, anyOf, not and examples" $ do
        schema <- definition "merged.merged" <$> declareDefinitions @Merged
        schema ^. #allOf
          @?= Just
            [ constraint "allOf a"
            , OpenApi.Inline $ mempty & #anyOf ?~ [constraint "anyOf a"]
            , OpenApi.Inline $ mempty & #not ?~ constraint "not a"
            , constraint "allOf b"
            ]
        schema ^. #anyOf @?= Just [constraint "anyOf b"]
        schema ^. #not @?= Just (constraint "not b")
        schema ^. #example @?= Just (object ["a" .= (1 :: Int), "b" .= (2 :: Int), "tag" .= ("merged" :: Text)])
        sort (schema ^. #required) @?= ["a", "b", "tag"]
    , testCase "An example from only one argument" $ do
        schema <- definition "half_example.half_example" <$> declareDefinitions @HalfExample
        schema ^. #example @?= Nothing
    , testCase "Different additionalProperties" $ do
        result <- try @ErrorCall . evaluate $ toSchema (Proxy @AdditionalClash)
        case result of
          Left (ErrorCall message) ->
            assertBool message $ "tagged-json: two positional constructor arguments both have different additionalProperties." `isPrefixOf` message
          Right _ -> assertFailure "expected an additionalProperties clash"
    , testCase "Same additionalProperties" $
        toSchema (Proxy @SameAdditional) ^. #additionalProperties @?= Just (OpenApi.AdditionalPropertiesAllowed False)
    ]

{- | openapi3's validator checks only the oneOf branches of a schema that has both properties and
oneOf, so it rejects valid values of nested sums. If these tests fail, openapi3 got fixed:
update the README and CHANGELOG notes.
-}
openApiValidatorTests :: TestTree
openApiValidatorTests =
  testGroup
    "openapi3 validateToJSON"
    [ testCase "Sum" $
        OpenApi.validateToJSON (SumPair (MkPair 1 2)) @?= []
    , testCase "Nested sum is rejected" $
        assertRejected $
          OpenApi.validateToJSON (SumNested (NestedPair1 (MkPair 1 2)))
    , testCase "Sum next to another positional argument is rejected" $
        assertRejected $
          OpenApi.validateToJSON (SumAndProduct (NestedPair1 (MkPair 1 2)) (MkTriple 1 2 3))
    ]
 where
  assertRejected errors =
    assertBool (show errors) $ any ("Value not valid under any of 'oneOf' schemas" `isPrefixOf`) errors

positionalOneOfTests :: TestTree
positionalOneOfTests =
  testGroup
    "Positional arguments with a oneOf"
    [ testCase "Two arguments with a oneOf" $ do
        result <- try @ErrorCall $ declareDefinitions @TwoSums
        case result of
          Left (ErrorCall message) ->
            assertBool message $ "tagged-json: two positional constructor arguments both have a oneOf schema." `isPrefixOf` message
          Right _ -> assertFailure "expected a oneOf clash"
    , testCase "One argument with a oneOf" $ do
        definitions <- declareDefinitions @SumAndProduct
        length definitions @?= 3
    ]

declareDefinitions :: forall a. (ToSchema a) => IO (OpenApi.Definitions Schema)
declareDefinitions = do
  let definitions = fst $ runDeclare (OpenApi.declareSchemaRef (Proxy @a)) mempty
  _ <- evaluate . BL.length $ encode definitions
  pure definitions

definitionNames :: OpenApi.Definitions Schema -> [Text]
definitionNames definitions = case toJSON definitions of
  Object o -> sort $ Key.toText <$> KeyMap.keys o
  _otherwise -> []

definition :: Key.Key -> OpenApi.Definitions Schema -> Schema
definition name definitions = case toJSON definitions of
  Object o | Just value <- KeyMap.lookup name o, Success schema <- fromJSON value -> schema
  _otherwise -> error $ "no definition " <> show name <> " in " <> show (definitionNames definitions)

schemaNameClashTests :: TestTree
schemaNameClashTests =
  testGroup
    "Schema name clashes"
    [ testCase "Different schemas with the same name" $ do
        result <- try @ErrorCall $ declareDefinitions @WithClash
        case result of
          Left (ErrorCall message) ->
            assertBool message $ "tagged-json: schema name \"clash\" is already declared with a different schema." `isPrefixOf` message
          Right _ -> assertFailure "expected a schema name clash"
    , testCase "Same type used twice" $ do
        definitions <- declareDefinitions @SameTypeTwice
        length definitions @?= 2
    , testCase "Recursive type" $ do
        definitions <- declareDefinitions @Chain
        length definitions @?= 3
    , testCase "Branch schema name taken by another type" $ do
        result <- try @ErrorCall $ declareDefinitions @WithBranchClash
        case result of
          Left (ErrorCall message) ->
            assertBool message $ "tagged-json: schema name \"variant.a\" is already declared with a different schema." `isPrefixOf` message
          Right _ -> assertFailure "expected a schema name clash"
    , testCase "Payload type named like a branch of its sum type" $ do
        definitions <- declareDefinitions @ChainAndLink
        definitionNames definitions @?= ["chain", "chain.end", "chain.link", "chain_and_link", "chain_link"]
    , testCase "Tags that map to the same branch name" $ do
        result <- try @ErrorCall $ declareDefinitions @DuplicateBranchNames
        case result of
          Left (ErrorCall message) ->
            assertBool message $ "tagged-json: tags \"a+\", \"a \" of \"DuplicateBranchNames\" all map to the branch schema name \"DuplicateBranchNames.a_\"." `isPrefixOf` message
          Right _ -> assertFailure "expected a branch name clash"
    , testCase "Non-ASCII characters in branch names" $ do
        definitions <- declareDefinitions @NonAsciiTag
        definitionNames definitions @?= ["NonAsciiTag", "NonAsciiTag.Plain", "NonAsciiTag.caf_"]
    , testCase "Branch without a tag" $ do
        result <- try @ErrorCall $ declareDefinitions @UntaggedBranch
        case result of
          Left (ErrorCall message) ->
            assertBool message $ "tagged-json: a oneOf branch of \"untagged_branch\" has no tag" `isPrefixOf` message
          Right _ -> assertFailure "expected an error for a branch without a tag"
    , testCase "Mutually recursive types through a hand-written instance" $ do
        definitions <- declareDefinitions @Outer
        length definitions @?= 2
    ]

-- Testing Custom instances

data CustomInstances
  = Custom CustomData
  | Empty
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema) via Tagged "" "tag" CustomInstances

instance SchemaDetails CustomInstances where
  schemaDescription = Just "Description for CustomInstances"
  schemaExample = Just . Custom $ MkCustomData 10 True

-- Custom instances for Fields* classes
data CustomData = MkCustomData
  { v1 :: Int
  , v2 :: Bool
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON CustomData where
  parseJSON = withObject "CustomData" $ \o -> MkCustomData <$> (o .: "v1") <*> (o .: "v2")

instance ToKeyMap CustomData where
  toSeries MkCustomData {..} = "v1" .= v1 <> "v2" .= v2
  toPairs MkCustomData {..} = [("v1", toJSON v1), ("v2", toJSON v2)]

instance ToSchema CustomData where
  declareNamedSchema _ = pure $ NamedSchema (Just "CustomData") (mempty & (#description ?~ "CustomData description"))

testCustomInstances :: TestTree
testCustomInstances =
  testGroup
    "Custom Instances"
    [ toFromJsonTest
    , toSchemaTest
    ]
 where
  toSchemaTest :: TestTree
  toSchemaTest =
    testCase "ToSchema" $
      encode (toSchema $ Proxy @CustomInstances)
        @?= "{\"description\":\"Description for CustomInstances\",\"discriminator\":{\"mapping\":{\"custom\":\"#/components/schemas/custom_instances.custom\",\"empty\":\"#/components/schemas/custom_instances.empty\"},\"propertyName\":\"tag\"},\"example\":{\"tag\":\"custom\",\"v1\":10,\"v2\":true},\"oneOf\":[{\"$ref\":\"#/components/schemas/custom_instances.custom\"},{\"$ref\":\"#/components/schemas/custom_instances.empty\"}],\"title\":\"custom_instances\",\"type\":\"object\"}"

  toFromJsonTest :: TestTree
  toFromJsonTest =
    testCase "ToJSON" $
      testEncodeDecode (Custom $ MkCustomData 5 False) "{\"tag\":\"custom\",\"v1\":5,\"v2\":false}"

testToSchema :: forall a. (ToSchema a) => ByteString -> Assertion
testToSchema s = do
  encode (toSchema $ Proxy @a) @?= s

testDefinitions :: forall a. (ToSchema a) => ByteString -> Assertion
testDefinitions s = do
  definitions <- declareDefinitions @a
  encode definitions @?= s

testNamedSchema :: forall a. (ToSchema a) => Text -> Assertion
testNamedSchema s = do
  let namedSchema = undeclare (declareNamedSchema $ Proxy @a)
  namedSchema._namedSchemaName @?= Just s

testEncodeDecode :: (ToJSON a, FromJSON a, Eq a, Show a) => a -> ByteString -> Assertion
testEncodeDecode o s = do
  eitherDecode s @?= Right o
  encode o @?= s

-- Testing omitNothingFields

data OmitNothingOption (bool :: Bool)

instance HasTaggedOptions (OmitNothingOption 'True) where
  taggedOptions = defaultTaggedOptions {Tagged.omitNothingFields = True}

instance HasTaggedOptions (OmitNothingOption 'False) where
  taggedOptions = defaultTaggedOptions {Tagged.omitNothingFields = False}

type OmitNothingTaggedJSON onf = GUntagged (OmitNothingOption onf)

data OmitNothingFields = OmitNothingFields
  { hello :: Maybe Int
  , world :: Maybe (Maybe Int)
  , (!) :: Maybe (Maybe Int)
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via OmitNothingTaggedJSON 'True OmitNothingFields

data DontOmitNothingFields = DontOmitNothingFields
  { hello :: Maybe Int
  , world :: Maybe (Maybe Int)
  , (!) :: Maybe (Maybe Int)
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via OmitNothingTaggedJSON 'False DontOmitNothingFields

testOmitNothingFields :: TestTree
testOmitNothingFields =
  testGroup
    "omitNothingFields"
    [ testCase "True" $
        encode (OmitNothingFields Nothing (Just Nothing) (Just (Just 5))) @?= "{\"world\":null,\"!\":5}"
    , testCase "False" $ do
        encode (DontOmitNothingFields Nothing (Just Nothing) (Just (Just 5))) @?= "{\"hello\":null,\"world\":null,\"!\":5}"
    ]

data CustomOmitted = MkCustomOmitted
  { mandatory :: Int
  , omitted :: Omitted
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON, ToKeyMap) via Untagged "" CustomOmitted

-- Testing omittedField

type OmittedTaggedJSON = Untagged "" Omitted

data Omitted = MkOmitted
  { a :: Int
  , b :: Bool
  }
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, ToKeyMap) via OmittedTaggedJSON

omittedValue :: Omitted
omittedValue = MkOmitted 1 True

instance FromJSON Omitted where
  parseJSON = fmap (.unwrap) . parseJSON @OmittedTaggedJSON
  omittedField = Just omittedValue

testOmittedField :: TestTree
testOmittedField =
  testGroup
    "omittedField"
    [ testCase "FromJSON" $
        decode "{\"mandatory\":0}" @?= Just (MkCustomOmitted 0 omittedValue)
    , testCase "ToJSON" $
        encode (MkCustomOmitted 0 omittedValue) @?= "{\"mandatory\":0,\"omitted\":{\"a\":1,\"b\":true}}"
    ]

testDualPrefix :: TestTree
testDualPrefix =
  testGroup
    "DualPrefix"
    [ testCase "encode ConA" $
        encode (ConA 42) @?= "{\"type\":\"a\",\"val\":42}"
    , testCase "encode ConB" $
        encode (ConB 0) @?= "{\"type\":\"b\",\"val\":0}"
    , testCase "decode ConA" $
        eitherDecode "{\"type\":\"a\",\"val\":42}" @?= Right (ConA 42)
    , testCase "decode ConB" $
        eitherDecode "{\"type\":\"b\",\"val\":0}" @?= Right (ConB 0)
    ]

main :: IO ()
main = defaultMain allTests
