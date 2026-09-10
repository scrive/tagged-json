{-# LANGUAGE AllowAmbiguousTypes #-}

module Main where

import Data.Aeson
import Data.ByteString.Lazy (ByteString)
import Data.Int
import Data.OpenApi (NamedSchema (..), Schema (..), ToSchema (..), toSchema)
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
    , testCustomInstances
    , testOmitNothingFields
    , testOmittedField
    , testDualPrefix
    , testGeneric1
    , testNameOptions
    , testSchemaTagDescription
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
          "{\"description\":\"SumParam\",\"oneOf\":[{\"properties\":{\"sum_param_inner\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"},\"tag\":{\"enum\":[\"sum_param_a\"],\"type\":\"string\"}},\"required\":[\"tag\",\"sum_param_inner\"],\"title\":\"sum_param_a\",\"type\":\"object\"},{\"properties\":{\"sum_param_inner\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"},\"tag\":{\"enum\":[\"sum_param_b\"],\"type\":\"string\"}},\"required\":[\"tag\",\"sum_param_inner\"],\"title\":\"sum_param_b\",\"type\":\"object\"}],\"title\":\"sum_param\",\"type\":\"object\"}"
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
        testToSchema @Variant "{\"description\":\"Variant type\",\"example\":{\"variant\":\"a\"},\"oneOf\":[{\"properties\":{\"variant\":{\"enum\":[\"a\"],\"type\":\"string\"}},\"required\":[\"variant\"],\"title\":\"a\",\"type\":\"object\"},{\"properties\":{\"variant\":{\"enum\":[\"b\"],\"type\":\"string\"}},\"required\":[\"variant\"],\"title\":\"b\",\"type\":\"object\"}],\"title\":\"variant\",\"type\":\"object\"}"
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
        testToSchema @SumType "{\"description\":\"Sum type\",\"example\":{\"sum_tag\":\"unit\"},\"oneOf\":[{\"description\":\"Pair type\",\"example\":{\"x\":6,\"y\":9},\"properties\":{\"sum_tag\":{\"enum\":[\"pair\"],\"type\":\"string\"},\"x\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"},\"y\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"}},\"required\":[\"sum_tag\",\"x\",\"y\"],\"title\":\"pair\",\"type\":\"object\"},{\"description\":\"Maybe type\",\"example\":{\"high\":null,\"low\":0},\"properties\":{\"high\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"},\"low\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"},\"sum_tag\":{\"enum\":[\"pair_maybe\"],\"type\":\"string\"}},\"required\":[\"sum_tag\"],\"title\":\"pair_maybe\",\"type\":\"object\"},{\"oneOf\":[{\"description\":\"Pair type\",\"example\":{\"x\":6,\"y\":9},\"properties\":{\"nested_tag\":{\"enum\":[\"pair1\"],\"type\":\"string\"},\"sum_tag\":{\"enum\":[\"nested\"],\"type\":\"string\"},\"x\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"},\"y\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"}},\"required\":[\"sum_tag\",\"nested_tag\",\"x\",\"y\"],\"title\":\"pair1\",\"type\":\"object\"},{\"description\":\"Pair type\",\"example\":{\"x\":6,\"y\":9},\"properties\":{\"nested_tag\":{\"enum\":[\"pair2\"],\"type\":\"string\"},\"sum_tag\":{\"enum\":[\"nested\"],\"type\":\"string\"},\"x\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"},\"y\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"}},\"required\":[\"sum_tag\",\"nested_tag\",\"x\",\"y\"],\"title\":\"pair2\",\"type\":\"object\"}],\"title\":\"nested\",\"type\":\"object\"},{\"description\":\"Variant type\",\"example\":{\"variant\":\"a\"},\"oneOf\":[{\"properties\":{\"sum_tag\":{\"enum\":[\"variant\"],\"type\":\"string\"},\"variant\":{\"enum\":[\"a\"],\"type\":\"string\"}},\"required\":[\"sum_tag\",\"variant\"],\"title\":\"a\",\"type\":\"object\"},{\"properties\":{\"sum_tag\":{\"enum\":[\"variant\"],\"type\":\"string\"},\"variant\":{\"enum\":[\"b\"],\"type\":\"string\"}},\"required\":[\"sum_tag\",\"variant\"],\"title\":\"b\",\"type\":\"object\"}],\"title\":\"variant\",\"type\":\"object\"},{\"properties\":{\"sum_tag\":{\"enum\":[\"unit\"],\"type\":\"string\"}},\"required\":[\"sum_tag\"],\"title\":\"unit\",\"type\":\"object\"}],\"title\":\"sum_type\",\"type\":\"object\"}"
    , testCase "NestedSumType" $
        testToSchema @NestedSumType "{\"oneOf\":[{\"description\":\"Pair type\",\"example\":{\"x\":6,\"y\":9},\"properties\":{\"nested_tag\":{\"enum\":[\"pair1\"],\"type\":\"string\"},\"x\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"},\"y\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"}},\"required\":[\"nested_tag\",\"x\",\"y\"],\"title\":\"pair1\",\"type\":\"object\"},{\"description\":\"Pair type\",\"example\":{\"x\":6,\"y\":9},\"properties\":{\"nested_tag\":{\"enum\":[\"pair2\"],\"type\":\"string\"},\"x\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"},\"y\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"}},\"required\":[\"nested_tag\",\"x\",\"y\"],\"title\":\"pair2\",\"type\":\"object\"}],\"title\":\"nested_sum_type\",\"type\":\"object\"}"
    , testCase "SumOfProducts" $
        testToSchema @SumOfProducts "{\"description\":\"SumOfProducts\",\"example\":{\"a\":1,\"b\":2,\"c\":3,\"sum_tag\":\"sum_product2\",\"x\":1,\"y\":2},\"oneOf\":[{\"description\":\"Triple type\",\"example\":{\"a\":1,\"b\":2,\"c\":3},\"properties\":{\"a\":{\"maximum\":255,\"minimum\":0,\"type\":\"integer\"},\"b\":{\"maximum\":255,\"minimum\":0,\"type\":\"integer\"},\"c\":{\"maximum\":255,\"minimum\":0,\"type\":\"integer\"},\"sum_tag\":{\"enum\":[\"sum_product1\"],\"type\":\"string\"},\"x\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"},\"y\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"}},\"required\":[\"sum_tag\",\"x\",\"y\",\"a\",\"b\",\"c\"],\"title\":\"sum_product1\",\"type\":\"object\"},{\"description\":\"Pair type\",\"example\":{\"x\":6,\"y\":9},\"properties\":{\"a\":{\"maximum\":255,\"minimum\":0,\"type\":\"integer\"},\"b\":{\"maximum\":255,\"minimum\":0,\"type\":\"integer\"},\"c\":{\"maximum\":255,\"minimum\":0,\"type\":\"integer\"},\"sum_tag\":{\"enum\":[\"sum_product2\"],\"type\":\"string\"},\"x\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"},\"y\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"}},\"required\":[\"sum_tag\",\"a\",\"b\",\"c\",\"x\",\"y\"],\"title\":\"sum_product2\",\"type\":\"object\"}],\"title\":\"sum_of_products\",\"type\":\"object\"}"
    , testCase "InlineSum" $
        testToSchema @InlineSum "{\"description\":\"Inline Sum type\",\"example\":{\"tag\":\"inline1\",\"un_val\":10},\"oneOf\":[{\"properties\":{\"tag\":{\"enum\":[\"inline1\"],\"type\":\"string\"},\"un_val\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"}},\"required\":[\"tag\",\"un_val\"],\"title\":\"inline1\",\"type\":\"object\"},{\"properties\":{\"tag\":{\"enum\":[\"inline2\"],\"type\":\"string\"},\"un_val\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"}},\"required\":[\"tag\",\"un_val\"],\"title\":\"inline2\",\"type\":\"object\"}],\"title\":\"inline_sum\",\"type\":\"object\"}"
    , testCase "MaybeType" $
        testToSchema @MaybeType "{\"description\":\"Maybe type\",\"example\":{\"high\":null,\"low\":0},\"properties\":{\"high\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"},\"low\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"}},\"title\":\"maybe_type\",\"type\":\"object\"}"
    ]

-- Testing datatypeName and schemaName

data WithNameModifierOption (bool :: Bool)

instance HasTaggedOptions (WithNameModifierOption 'True) where
  taggedOptions = defaultTaggedOptions {Tagged.datatypeName = defaultNameOptions {Tagged.style = LowerCase}}

instance HasTaggedOptions (WithNameModifierOption 'False) where
  taggedOptions = defaultTaggedOptions {Tagged.datatypeName = defaultNameOptions}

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

-- Testing schemaTagDescription

{- | Tag descriptions are looked up per constructor tag, keyed by the tag as it
appears in JSON - that is, after the `constructorTag` `NameOptions` have been
applied to the constructor name.
-}
data TagDescribed
  = TagDescribedFirst Pair
  | TagDescribedSecond
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema) via Tagged "TagDescribed" "tag" TagDescribed

instance SchemaDetails TagDescribed where
  schemaTagDescription = \case
    "first" -> Just "The first variant"
    _otherwise -> Nothing

-- | Single-constructor types reach `constructorSchema` by a different route.
newtype TagDescribedSingle = MkTagDescribedSingle Pair
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema) via Tagged "Mk" "tag" TagDescribedSingle

instance SchemaDetails TagDescribedSingle where
  schemaTagDescription = const $ Just "Always described"

-- | The Generic1 path overwrites `tagDescription` at its own call site.
newtype TagDescribedParam a = TagDescribedParam {tdpInner :: a}
  deriving stock (Eq, Show, Generic1)
  deriving (ToJSON, FromJSON, ToSchema) via Tagged1 "" "tag" TagDescribedParam a

instance SchemaDetails (TagDescribedParam a) where
  schemaTagDescription = const $ Just "Parameterised tag"

testSchemaTagDescription :: TestTree
testSchemaTagDescription =
  testGroup
    "schemaTagDescription"
    [ testCase "applied per tag, omitted where Nothing" $
        testToSchema @TagDescribed "{\"oneOf\":[{\"description\":\"Pair type\",\"example\":{\"x\":6,\"y\":9},\"properties\":{\"tag\":{\"description\":\"The first variant\",\"enum\":[\"first\"],\"type\":\"string\"},\"x\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"},\"y\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"}},\"required\":[\"tag\",\"x\",\"y\"],\"title\":\"first\",\"type\":\"object\"},{\"properties\":{\"tag\":{\"enum\":[\"second\"],\"type\":\"string\"}},\"required\":[\"tag\"],\"title\":\"second\",\"type\":\"object\"}],\"title\":\"tag_described\",\"type\":\"object\"}"
    , testCase "single constructor" $
        testToSchema @TagDescribedSingle "{\"properties\":{\"tag\":{\"description\":\"Always described\",\"enum\":[\"tag_described_single\"],\"type\":\"string\"},\"x\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"},\"y\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"}},\"required\":[\"tag\",\"x\",\"y\"],\"title\":\"tag_described_single\",\"type\":\"object\"}"
    , testCase "Generic1" $
        testToSchema @(TagDescribedParam Int) "{\"properties\":{\"tag\":{\"description\":\"Parameterised tag\",\"enum\":[\"tag_described_param\"],\"type\":\"string\"},\"tdp_inner\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"}},\"required\":[\"tag\",\"tdp_inner\"],\"title\":\"tag_described_param\",\"type\":\"object\"}"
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
        @?= "{\"description\":\"Description for CustomInstances\",\"example\":{\"tag\":\"custom\",\"v1\":10,\"v2\":true},\"oneOf\":[{\"description\":\"CustomData description\",\"properties\":{\"tag\":{\"enum\":[\"custom\"],\"type\":\"string\"}},\"required\":[\"tag\"],\"title\":\"custom\",\"type\":\"object\"},{\"properties\":{\"tag\":{\"enum\":[\"empty\"],\"type\":\"string\"}},\"required\":[\"tag\"],\"title\":\"empty\",\"type\":\"object\"}],\"title\":\"custom_instances\",\"type\":\"object\"}"

  toFromJsonTest :: TestTree
  toFromJsonTest =
    testCase "ToJSON" $
      testEncodeDecode (Custom $ MkCustomData 5 False) "{\"tag\":\"custom\",\"v1\":5,\"v2\":false}"

testToSchema :: forall a. (ToSchema a) => ByteString -> Assertion
testToSchema s = do
  encode (toSchema $ Proxy @a) @?= s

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

-- Testing NameOptions

{- | 'applyNameOptions' strips the prefix, then the suffix, then applies the
style to what remains.
-}
testNameOptions :: TestTree
testNameOptions =
  testGroup
    "NameOptions"
    [ testGroup
        "NameStyle"
        [ testCase "AsIs" $ applyStyle AsIs "objectWithTag" @?= "objectWithTag"
        , testCase "SnakeCase" $ do
            applyStyle SnakeCase "objectWithTag" @?= "object_with_tag"
            -- digits are not treated as word boundaries
            applyStyle SnakeCase "SumProduct1" @?= "sum_product1"
        , testCase "KebabCase" $
            applyStyle KebabCase "objectWithTag" @?= "object-with-tag"
        , testCase "CamelCase" $ do
            applyStyle CamelCase "object_with_tag" @?= "objectWithTag"
            applyStyle CamelCase "object-with-tag" @?= "objectWithTag"
            applyStyle CamelCase "ObjectWithTag" @?= "objectWithTag"
        , testCase "PascalCase" $ do
            applyStyle PascalCase "object_with_tag" @?= "ObjectWithTag"
            applyStyle PascalCase "objectWithTag" @?= "ObjectWithTag"
        , testCase "LowerCase" $ applyStyle LowerCase "ObjectWithTag" @?= "objectwithtag"
        , testCase "UpperCase" $ applyStyle UpperCase "ObjectWithTag" @?= "OBJECTWITHTAG"
        , testCase "runs of capitals are a single word" $ do
            -- documented limitation: CamelCase and PascalCase cannot recover
            -- the original spelling of an acronym
            applyStyle SnakeCase "HTTPServer" @?= "http_server"
            applyStyle PascalCase "HTTPServer" @?= "Httpserver"
        ]
    , testGroup
        "affixes"
        [ testCase "prefix is stripped" $
            applyNameOptions defaultNameOptions {prefix = "pt"} "ptX" @?= "X"
        , testCase "suffix is stripped" $
            applyNameOptions defaultNameOptions {suffix = "Field"} "xField" @?= "x"
        , testCase "stripping is total" $ do
            applyNameOptions defaultNameOptions {prefix = "zz"} "ptX" @?= "ptX"
            applyNameOptions defaultNameOptions {suffix = "zz"} "ptX" @?= "ptX"
        , testCase "prefix is stripped before the suffix" $
            applyNameOptions defaultNameOptions {prefix = "ab", suffix = "bc"} "abc" @?= "c"
        , testCase "affixes are stripped before the style is applied" $
            -- stripping after snake_casing would leave "pt_x" unmatched
            applyNameOptions defaultNameOptions {prefix = "pt", style = SnakeCase} "ptXCoord"
              @?= "x_coord"
        , testCase "prefix, suffix and style together" $
            applyNameOptions
              defaultNameOptions {prefix = "get", suffix = "Value", style = SnakeCase}
              "getUserIdValue"
              @?= "user_id"
        ]
    ]
 where
  applyStyle :: NameStyle -> String -> String
  applyStyle s = applyNameOptions defaultNameOptions {style = s}

main :: IO ()
main = defaultMain allTests
