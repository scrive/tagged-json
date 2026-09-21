{-# LANGUAGE TemplateHaskell #-}

{- | The same types as "Main", derived with Template Haskell instead of
@DerivingVia@. Each test asserts the same golden string as its counterpart in
"Main".

Any difference between the two derivation strategies fails an assertion here.
-}
module TestTemplateHaskell (templateHaskellTests) where

import Data.Aeson (Value (..), decode, eitherDecode, encode, withObject, (.:))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (FromJSON (..), ToJSON (..), (.=))
import Data.Int
import Data.OpenApi (NamedSchema (..), Schema (..), ToSchema (..), toSchema)
import Data.Proxy (Proxy (..))
import Data.Word
import Deriving.TaggedJson.TH
import Optics ((&), (?~))
import Test.Tasty
import Test.Tasty.HUnit
import TestTaggedJson (dataNameOptions, dualPrefixOptions, exampleTaggedOptions, omitNothingOptions, testEncodeDecode, testNamedSchema, testToSchema)

-- * Types, each followed by the splice that derives its instances

data Unit = MkUnit
  deriving stock (Eq, Show)

instance SchemaDetails Unit where
  schemaDescription = Just "Unit type"
  schemaExample = Just MkUnit
  schemaDefault = Just MkUnit
  schemaCustomize schema = schema {_schemaDeprecated = Just True}

$(deriveUntagged [DeriveToJSON, DeriveFromJSON, DeriveToSchema] (exampleTaggedOptions "") ''Unit)

data UnitWithTag = MkUnitWithTag
  deriving stock (Eq, Show)

instance SchemaDetails UnitWithTag where
  schemaDescription = Just "UnitWithTag"
  schemaExample = Just MkUnitWithTag

$(deriveTagged [DeriveToKeyMap, DeriveToJSON, DeriveFromJSON, DeriveToSchema] "tag" (exampleTaggedOptions "Mk") ''UnitWithTag)

data ObjectWithTag = ObjectWithTag {number :: Int, string :: String}
  deriving stock (Eq, Show)

instance SchemaDetails ObjectWithTag where
  schemaDescription = Just "ObjectWithTag"
  schemaExample = Just $ ObjectWithTag 123 "asdf"

$(deriveTagged [DeriveToKeyMap, DeriveToJSON, DeriveFromJSON, DeriveToSchema] "tag" (exampleTaggedOptions "") ''ObjectWithTag)

data ObjectWithoutTag = ObjectWithoutTag {number :: Int, string :: String}
  deriving stock (Eq, Show)

instance SchemaDetails ObjectWithoutTag where
  schemaDescription = Just "ObjectWithoutTag"
  schemaExample = Just $ ObjectWithoutTag 123 "asdf"

$(deriveUntagged [DeriveToKeyMap, DeriveToJSON, DeriveFromJSON, DeriveToSchema] (exampleTaggedOptions "") ''ObjectWithoutTag)

data Variant
  = MkA
  | MkB
  deriving stock (Eq, Show)

instance SchemaDetails Variant where
  schemaDescription = Just "Variant type"
  schemaExample = Just MkA

$(deriveTagged [DeriveToKeyMap, DeriveToJSON, DeriveFromJSON, DeriveToSchema] "variant" (exampleTaggedOptions "Mk") ''Variant)

data Pair = MkPair
  { ptX :: Int8
  , ptY :: Int8
  }
  deriving stock (Eq, Show)

instance SchemaDetails Pair where
  schemaDescription = Just "Pair type"
  schemaExample = Just $ MkPair 6 9

$(deriveUntagged [DeriveToKeyMap, DeriveToJSON, DeriveFromJSON, DeriveToSchema] (exampleTaggedOptions "pt") ''Pair)

data Triple = MkTriple
  { a :: Word8
  , b :: Word8
  , c :: Word8
  }
  deriving stock (Eq, Show)

instance SchemaDetails Triple where
  schemaDescription = Just "Triple type"
  schemaExample = Just $ MkTriple 1 2 3

$(deriveUntagged [DeriveToKeyMap, DeriveToJSON, DeriveFromJSON, DeriveToSchema] (exampleTaggedOptions "") ''Triple)

newtype NewtypeInline = MkNewtypeInline {unValue :: Int}
  deriving stock (Eq, Show)

instance SchemaDetails NewtypeInline where
  schemaDescription = Just "NewtypeInline"
  schemaExample = Just $ MkNewtypeInline 8

$(deriveUntagged [DeriveToJSON, DeriveFromJSON, DeriveToSchema] (exampleTaggedOptions "un") ''NewtypeInline)

newtype NewtypeNested = MkNewtypeNestedType Triple
  deriving stock (Eq, Show)

instance SchemaDetails NewtypeNested where
  schemaDescription = Just "NewtypeNested"
  schemaExample = Just . MkNewtypeNestedType $ MkTriple 1 2 3

$(deriveUntagged [DeriveToJSON, DeriveFromJSON, DeriveToSchema] (exampleTaggedOptions "") ''NewtypeNested)

newtype NewtypeNestedWithTag = MkNewtypeNestedWithTag Pair
  deriving stock (Eq, Show)

instance SchemaDetails NewtypeNestedWithTag where
  schemaDescription = Just "NewtypeNestedWithTag"
  schemaExample = Just . MkNewtypeNestedWithTag $ MkPair 1 2

$(deriveTagged [DeriveToJSON, DeriveFromJSON, DeriveToSchema] "tag" (exampleTaggedOptions "Mk") ''NewtypeNestedWithTag)

newtype NestedType = MkNestedType Pair
  deriving stock (Eq, Show)

instance SchemaDetails NestedType where
  schemaDescription = Just "NestedType"
  schemaExample = Just $ MkNestedType (MkPair 1 2)

$(deriveTagged [DeriveToKeyMap, DeriveToJSON, DeriveFromJSON, DeriveToSchema] "" (exampleTaggedOptions "Mk") ''NestedType)

data ProductType = ProductType Pair Triple
  deriving stock (Eq, Show)

instance SchemaDetails ProductType where
  schemaDescription = Just "ProductType"
  schemaExample = Just $ ProductType (MkPair 1 2) (MkTriple 4 5 6)

$(deriveUntagged [DeriveToKeyMap, DeriveToJSON, DeriveFromJSON, DeriveToSchema] (exampleTaggedOptions "") ''ProductType)

data ProductTypeWithTag = ProductTypeWithTag Pair Triple
  deriving stock (Eq, Show)

instance SchemaDetails ProductTypeWithTag where
  schemaDescription = Just "ProductTypeWithTag"
  schemaExample = Just $ ProductTypeWithTag (MkPair 1 2) (MkTriple 1 2 3)

$(deriveTagged [DeriveToKeyMap, DeriveToJSON, DeriveFromJSON, DeriveToSchema] "tag" (exampleTaggedOptions "") ''ProductTypeWithTag)

data MaybeType = MkMaybeType
  { maybeLow :: Maybe Int
  , maybeHigh :: Maybe Int
  }
  deriving stock (Eq, Show)

instance SchemaDetails MaybeType where
  schemaDescription = Just "Maybe type"
  schemaExample = Just $ MkMaybeType (Just 0) Nothing

$(deriveUntagged [DeriveToKeyMap, DeriveToJSON, DeriveFromJSON, DeriveToSchema] (exampleTaggedOptions "maybe") ''MaybeType)

data NestedSumType
  = NestedPair1 Pair
  | NestedPair2 Pair
  deriving stock (Eq, Show)

instance SchemaDetails NestedSumType

$(deriveTagged [DeriveToKeyMap, DeriveToJSON, DeriveFromJSON, DeriveToSchema] "nested_tag" (exampleTaggedOptions "Nested") ''NestedSumType)

data SumType
  = SumPair Pair
  | SumPairMaybe MaybeType
  | SumNested NestedSumType
  | SumVariant Variant
  | SumUnit
  deriving stock (Eq, Show)

instance SchemaDetails SumType where
  schemaDescription = Just "Sum type"
  schemaExample = Just SumUnit

$(deriveTagged [DeriveToJSON, DeriveFromJSON, DeriveToSchema] "sum_tag" (exampleTaggedOptions "Sum") ''SumType)

data SumOfProducts
  = SumProduct1 Pair Triple
  | SumProduct2 Triple Pair
  deriving stock (Eq, Show)

instance SchemaDetails SumOfProducts where
  schemaDescription = Just "SumOfProducts"
  schemaExample = Just $ SumProduct2 (MkTriple 1 2 3) (MkPair 1 2)

$(deriveTagged [DeriveToKeyMap, DeriveToJSON, DeriveFromJSON, DeriveToSchema] "sum_tag" (exampleTaggedOptions "") ''SumOfProducts)

data InlineSum
  = Inline1 {unVal :: Int}
  | Inline2 {unVal :: Int}
  deriving stock (Eq, Show)

instance SchemaDetails InlineSum where
  schemaDescription = Just "Inline Sum type"
  schemaExample = Just $ Inline1 10

$(deriveTagged [DeriveToKeyMap, DeriveToJSON, DeriveFromJSON, DeriveToSchema] "tag" (exampleTaggedOptions "") ''InlineSum)

data DualPrefixSum
  = ConA {fieldVal :: Int}
  | ConB {fieldVal :: Int}
  deriving stock (Eq, Show)

$(deriveTagged [DeriveToJSON, DeriveFromJSON] "type" (dualPrefixOptions "field" "Con") ''DualPrefixSum)

-- * Parameterized types, which the Template Haskell path treats like any other

newtype WrapperNamed a = WrapperNamed {wnInner :: a}
  deriving stock (Eq, Show)

instance SchemaDetails (WrapperNamed a) where
  schemaDescription = Just "WrapperNamed"

$(deriveUntagged [DeriveToJSON, DeriveFromJSON, DeriveToSchema] (exampleTaggedOptions "wn") ''WrapperNamed)

data NamedParam a = NamedParam
  { npInner :: a
  , npFixed :: Int
  }
  deriving stock (Eq, Show)

instance SchemaDetails (NamedParam a) where
  schemaDescription = Just "NamedParam"

$(deriveUntagged [DeriveToJSON, DeriveFromJSON, DeriveToSchema] (exampleTaggedOptions "np") ''NamedParam)

data SumParam a
  = SumParamA {sumParamInner :: a}
  | SumParamB {sumParamInner :: a}
  deriving stock (Eq, Show)

instance SchemaDetails (SumParam a) where
  schemaDescription = Just "SumParam"

$(deriveTagged [DeriveToJSON, DeriveFromJSON, DeriveToSchema] "tag" (exampleTaggedOptions "") ''SumParam)

newtype WithMaybeParam a = WithMaybeParam {wmpVal :: Maybe a}
  deriving stock (Eq, Show)

instance SchemaDetails (WithMaybeParam a) where
  schemaDescription = Just "WithMaybeParam"

$(deriveUntagged [DeriveToJSON, DeriveFromJSON, DeriveToSchema] (exampleTaggedOptions "wmp") ''WithMaybeParam)

-- * omitNothingFields

data OmitNothingFields = OmitNothingFields
  { hello :: Maybe Int
  , world :: Maybe (Maybe Int)
  , (!) :: Maybe (Maybe Int)
  }
  deriving stock (Eq, Show)

$(deriveUntagged [DeriveToJSON, DeriveFromJSON] (omitNothingOptions True) ''OmitNothingFields)

data DontOmitNothingFields = DontOmitNothingFields
  { hello :: Maybe Int
  , world :: Maybe (Maybe Int)
  , (!) :: Maybe (Maybe Int)
  }
  deriving stock (Eq, Show)

$(deriveUntagged [DeriveToJSON, DeriveFromJSON] (omitNothingOptions False) ''DontOmitNothingFields)

-- * omittedField

data Omitted = MkOmitted
  { a :: Int
  , b :: Bool
  }
  deriving stock (Eq, Show)

$(deriveUntagged [DeriveToKeyMap, DeriveToJSON] (exampleTaggedOptions "") ''Omitted)

omittedValue :: Omitted
omittedValue = MkOmitted 1 True

instance FromJSON Omitted where
  parseJSON = withObject "Omitted" $ \o -> MkOmitted <$> o .: "a" <*> o .: "b"
  omittedField = Just omittedValue

data CustomOmitted = MkCustomOmitted
  { mandatory :: Int
  , omitted :: Omitted
  }
  deriving stock (Eq, Show)

$(deriveUntagged [DeriveToKeyMap, DeriveToJSON, DeriveFromJSON] (exampleTaggedOptions "") ''CustomOmitted)

-- * Hand-written instances for a nested type

data CustomData = MkCustomData
  { v1 :: Int
  , v2 :: Bool
  }
  deriving stock (Eq, Show)

instance FromJSON CustomData where
  parseJSON = withObject "CustomData" $ \o -> MkCustomData <$> (o .: "v1") <*> (o .: "v2")

instance ToKeyMap CustomData where
  toSeries (MkCustomData x y) = "v1" .= x <> "v2" .= y
  toPairs (MkCustomData x y) = [("v1", toJSON x), ("v2", toJSON y)]

instance ToSchema CustomData where
  declareNamedSchema _ = pure $ NamedSchema (Just "CustomData") (mempty & (#description ?~ "CustomData description"))

data CustomInstances
  = Custom CustomData
  | Empty
  deriving stock (Eq, Show)

instance SchemaDetails CustomInstances where
  schemaDescription = Just "Description for CustomInstances"
  schemaExample = Just . Custom $ MkCustomData 10 True

$(deriveTagged [DeriveToJSON, DeriveFromJSON, DeriveToSchema] "tag" (exampleTaggedOptions "") ''CustomInstances)

-- * Datatype name modifiers

newtype UnmodifiedSchemaName = UnmodifiedSchemaName {unmodifiedA :: Int}
  deriving stock (Eq, Show)

instance SchemaDetails UnmodifiedSchemaName

$(deriveUntagged [DeriveToJSON, DeriveFromJSON, DeriveToSchema] (dataNameOptions AsIs) ''UnmodifiedSchemaName)

newtype ModifiedSchemaName = ModifiedSchemaName {modifiedA :: Int}
  deriving stock (Eq, Show)

instance SchemaDetails ModifiedSchemaName

$(deriveUntagged [DeriveToJSON, DeriveFromJSON, DeriveToSchema] (dataNameOptions LowerCase) ''ModifiedSchemaName)

newtype SetSchemaName = SetSchemaName {setA :: Int}
  deriving stock (Eq, Show)

instance SchemaDetails SetSchemaName where
  schemaName = Just "NewSchemaName"

$(deriveUntagged [DeriveToJSON, DeriveFromJSON, DeriveToSchema] (dataNameOptions LowerCase) ''SetSchemaName)

-- * Assertions

-- * Types whose instances are written by hand around a spliced expression

-- The types come first, then one derivation splice, then the hand-written
-- instances. The splice between them is what lets the expressions below reify
-- these types: `reify` only sees declaration groups that end before it.

-- | Every class this type has comes from an expression, not from a derivation.
data Plain = Plain {number :: Int, string :: String}
  deriving stock (Eq, Show)

-- | The tag may be left out on the wire. The parser fills it in first.
data Shape
  = ShapeCircle {size :: Int}
  | ShapeSquare {size :: Int}
  deriving stock (Eq, Show)

{- | The parser expression carries no type variable, so it fits under an
instance that has its own.
-}
data Envelope a = Envelope {payload :: a, note :: String}
  deriving stock (Eq, Show)

-- | A twin pair. One schema comes from an expression, the other from a derivation.
data SchemaBySplice = SchemaBySplice {number :: Int, optional :: Maybe String}
  deriving stock (Eq, Show)

data SchemaByInstance = SchemaByInstance {number :: Int, optional :: Maybe String}
  deriving stock (Eq, Show)

-- | A second twin pair, for a type that takes an argument.
data Box a = Box {contents :: a, label :: String}
  deriving stock (Eq, Show)

data BoxTwin = BoxTwin {contents :: Int, label :: String}
  deriving stock (Eq, Show)

instance SchemaDetails SchemaBySplice where
  schemaName = Just "twin"
  schemaDescription = Just "twin"

instance SchemaDetails SchemaByInstance where
  schemaName = Just "twin"
  schemaDescription = Just "twin"

instance SchemaDetails (Box Int) where
  schemaName = Just "box"

instance SchemaDetails BoxTwin where
  schemaName = Just "box"

$( concat
     <$> sequence
       [ deriveTagged [DeriveToJSON] "shape" (exampleTaggedOptions "Shape") ''Shape
       , deriveUntagged [DeriveToJSON] (exampleTaggedOptions "") ''Envelope
       , deriveUntagged [DeriveToJSON, DeriveFromJSON] (exampleTaggedOptions "") ''SchemaBySplice
       , deriveUntagged [DeriveToJSON, DeriveFromJSON, DeriveToSchema] (exampleTaggedOptions "") ''SchemaByInstance
       , deriveUntagged [DeriveToJSON, DeriveFromJSON] (exampleTaggedOptions "") ''Box
       , deriveUntagged [DeriveToJSON, DeriveFromJSON, DeriveToSchema] (exampleTaggedOptions "") ''BoxTwin
       ]
 )

instance ToKeyMap Plain where
  toPairs = $(mkUntaggedToPairs (exampleTaggedOptions "") ''Plain)
  toSeries = $(mkUntaggedToSeries (exampleTaggedOptions "") ''Plain)

instance ToJSON Plain where
  toJSON = $(mkUntaggedToJSON (exampleTaggedOptions "") ''Plain)
  toEncoding = $(mkUntaggedToEncoding (exampleTaggedOptions "") ''Plain)

instance FromJSON Plain where
  parseJSON = $(mkUntaggedParseJSON (exampleTaggedOptions "") ''Plain)

instance FromJSON Shape where
  parseJSON = withObject "Shape" $ \object' ->
    $(mkTaggedParseJSON "shape" (exampleTaggedOptions "Shape") ''Shape)
      . Object
      $ KeyMap.insertWith (\_new old -> old) "shape" (String "circle") object'

instance (FromJSON a) => FromJSON (Envelope a) where
  parseJSON = $(mkUntaggedParseJSON (exampleTaggedOptions "") ''Envelope)

instance ToSchema SchemaBySplice where
  declareNamedSchema _ = $(mkUntaggedDeclareNamedSchema (exampleTaggedOptions "") [t|SchemaBySplice|])

instance ToSchema (Box Int) where
  declareNamedSchema _ = $(mkUntaggedDeclareNamedSchema (exampleTaggedOptions "") [t|Box Int|])

-- * Test trees

templateHaskellTests :: TestTree
templateHaskellTests =
  testGroup
    "Template Haskell derivation"
    [ toFromJsonTests
    , toSchemaTests
    , namedSchemaTests
    , miscTests
    , expressionTests
    ]

{- | Every test here checks that a spliced expression behaves like the instance
the derivation would have written.
-}
expressionTests :: TestTree
expressionTests =
  testGroup
    "Expressions spliced into hand-written instances"
    [ testCase "every writer and the parser" $
        testEncodeDecode (Plain 1 "x") "{\"number\":1,\"string\":\"x\"}"
    , testCase "a parser that supplies a missing tag" $ do
        eitherDecode @Shape "{\"size\":3}" @?= Right (ShapeCircle 3)
        testEncodeDecode (ShapeSquare 4) "{\"shape\":\"square\",\"size\":4}"
    , testCase "a parser under an instance with its own variables" $
        testEncodeDecode (Envelope (5 :: Int) "hi") "{\"payload\":5,\"note\":\"hi\"}"
    , testCase "a schema that matches the derived one" $
        toSchema (Proxy @SchemaBySplice) @?= toSchema (Proxy @SchemaByInstance)
    , testCase "a schema for a type applied to an argument" $
        toSchema (Proxy @(Box Int)) @?= toSchema (Proxy @BoxTwin)
    ]

toFromJsonTests :: TestTree
toFromJsonTests =
  testGroup
    "ToJSON, FromJSON"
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
    , testCase "InlineSum" $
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
    , testCase "DualPrefix" $ do
        testEncodeDecode (ConA 42) "{\"type\":\"a\",\"val\":42}"
        testEncodeDecode (ConB 0) "{\"type\":\"b\",\"val\":0}"
    , testCase "WrapperNamed" $ do
        testEncodeDecode (WrapperNamed (42 :: Int)) "{\"inner\":42}"
        testEncodeDecode (WrapperNamed (Just (7 :: Int))) "{\"inner\":7}"
        testEncodeDecode (WrapperNamed (Nothing :: Maybe Int)) "{\"inner\":null}"
    , testCase "NamedParam" $
        testEncodeDecode (NamedParam (5 :: Int) 99) "{\"inner\":5,\"fixed\":99}"
    , testCase "SumParam" $ do
        testEncodeDecode (SumParamA (123 :: Int)) "{\"tag\":\"sum_param_a\",\"sum_param_inner\":123}"
        testEncodeDecode (SumParamB (7 :: Int)) "{\"tag\":\"sum_param_b\",\"sum_param_inner\":7}"
    , testCase "WithMaybeParam" $ do
        testEncodeDecode (WithMaybeParam (Just (1 :: Int))) "{\"val\":1}"
        testEncodeDecode (WithMaybeParam (Nothing :: Maybe Int)) "{\"val\":null}"
    , testCase "CustomInstances" $
        testEncodeDecode (Custom $ MkCustomData 5 False) "{\"tag\":\"custom\",\"v1\":5,\"v2\":false}"
    ]

toSchemaTests :: TestTree
toSchemaTests =
  testGroup
    "ToSchema"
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
    , testCase "NestedSumType" $
        testToSchema @NestedSumType "{\"oneOf\":[{\"description\":\"Pair type\",\"example\":{\"x\":6,\"y\":9},\"properties\":{\"nested_tag\":{\"enum\":[\"pair1\"],\"type\":\"string\"},\"x\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"},\"y\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"}},\"required\":[\"nested_tag\",\"x\",\"y\"],\"title\":\"pair1\",\"type\":\"object\"},{\"description\":\"Pair type\",\"example\":{\"x\":6,\"y\":9},\"properties\":{\"nested_tag\":{\"enum\":[\"pair2\"],\"type\":\"string\"},\"x\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"},\"y\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"}},\"required\":[\"nested_tag\",\"x\",\"y\"],\"title\":\"pair2\",\"type\":\"object\"}],\"title\":\"nested_sum_type\",\"type\":\"object\"}"
    , testCase "SumOfProducts" $
        testToSchema @SumOfProducts "{\"description\":\"SumOfProducts\",\"example\":{\"a\":1,\"b\":2,\"c\":3,\"sum_tag\":\"sum_product2\",\"x\":1,\"y\":2},\"oneOf\":[{\"description\":\"Triple type\",\"example\":{\"a\":1,\"b\":2,\"c\":3},\"properties\":{\"a\":{\"maximum\":255,\"minimum\":0,\"type\":\"integer\"},\"b\":{\"maximum\":255,\"minimum\":0,\"type\":\"integer\"},\"c\":{\"maximum\":255,\"minimum\":0,\"type\":\"integer\"},\"sum_tag\":{\"enum\":[\"sum_product1\"],\"type\":\"string\"},\"x\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"},\"y\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"}},\"required\":[\"sum_tag\",\"x\",\"y\",\"a\",\"b\",\"c\"],\"title\":\"sum_product1\",\"type\":\"object\"},{\"description\":\"Pair type\",\"example\":{\"x\":6,\"y\":9},\"properties\":{\"a\":{\"maximum\":255,\"minimum\":0,\"type\":\"integer\"},\"b\":{\"maximum\":255,\"minimum\":0,\"type\":\"integer\"},\"c\":{\"maximum\":255,\"minimum\":0,\"type\":\"integer\"},\"sum_tag\":{\"enum\":[\"sum_product2\"],\"type\":\"string\"},\"x\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"},\"y\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"}},\"required\":[\"sum_tag\",\"a\",\"b\",\"c\",\"x\",\"y\"],\"title\":\"sum_product2\",\"type\":\"object\"}],\"title\":\"sum_of_products\",\"type\":\"object\"}"
    , testCase "InlineSum" $
        testToSchema @InlineSum "{\"description\":\"Inline Sum type\",\"example\":{\"tag\":\"inline1\",\"un_val\":10},\"oneOf\":[{\"properties\":{\"tag\":{\"enum\":[\"inline1\"],\"type\":\"string\"},\"un_val\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"}},\"required\":[\"tag\",\"un_val\"],\"title\":\"inline1\",\"type\":\"object\"},{\"properties\":{\"tag\":{\"enum\":[\"inline2\"],\"type\":\"string\"},\"un_val\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"}},\"required\":[\"tag\",\"un_val\"],\"title\":\"inline2\",\"type\":\"object\"}],\"title\":\"inline_sum\",\"type\":\"object\"}"
    , testCase "MaybeType" $
        testToSchema @MaybeType "{\"description\":\"Maybe type\",\"example\":{\"high\":null,\"low\":0},\"properties\":{\"high\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"},\"low\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"}},\"title\":\"maybe_type\",\"type\":\"object\"}"
    , testCase "SumType" $
        testToSchema @SumType "{\"description\":\"Sum type\",\"example\":{\"sum_tag\":\"unit\"},\"oneOf\":[{\"description\":\"Pair type\",\"example\":{\"x\":6,\"y\":9},\"properties\":{\"sum_tag\":{\"enum\":[\"pair\"],\"type\":\"string\"},\"x\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"},\"y\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"}},\"required\":[\"sum_tag\",\"x\",\"y\"],\"title\":\"pair\",\"type\":\"object\"},{\"description\":\"Maybe type\",\"example\":{\"high\":null,\"low\":0},\"properties\":{\"high\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"},\"low\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"},\"sum_tag\":{\"enum\":[\"pair_maybe\"],\"type\":\"string\"}},\"required\":[\"sum_tag\"],\"title\":\"pair_maybe\",\"type\":\"object\"},{\"oneOf\":[{\"description\":\"Pair type\",\"example\":{\"x\":6,\"y\":9},\"properties\":{\"nested_tag\":{\"enum\":[\"pair1\"],\"type\":\"string\"},\"sum_tag\":{\"enum\":[\"nested\"],\"type\":\"string\"},\"x\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"},\"y\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"}},\"required\":[\"sum_tag\",\"nested_tag\",\"x\",\"y\"],\"title\":\"pair1\",\"type\":\"object\"},{\"description\":\"Pair type\",\"example\":{\"x\":6,\"y\":9},\"properties\":{\"nested_tag\":{\"enum\":[\"pair2\"],\"type\":\"string\"},\"sum_tag\":{\"enum\":[\"nested\"],\"type\":\"string\"},\"x\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"},\"y\":{\"maximum\":127,\"minimum\":-128,\"type\":\"integer\"}},\"required\":[\"sum_tag\",\"nested_tag\",\"x\",\"y\"],\"title\":\"pair2\",\"type\":\"object\"}],\"title\":\"nested\",\"type\":\"object\"},{\"description\":\"Variant type\",\"example\":{\"variant\":\"a\"},\"oneOf\":[{\"properties\":{\"sum_tag\":{\"enum\":[\"variant\"],\"type\":\"string\"},\"variant\":{\"enum\":[\"a\"],\"type\":\"string\"}},\"required\":[\"sum_tag\",\"variant\"],\"title\":\"a\",\"type\":\"object\"},{\"properties\":{\"sum_tag\":{\"enum\":[\"variant\"],\"type\":\"string\"},\"variant\":{\"enum\":[\"b\"],\"type\":\"string\"}},\"required\":[\"sum_tag\",\"variant\"],\"title\":\"b\",\"type\":\"object\"}],\"title\":\"variant\",\"type\":\"object\"},{\"properties\":{\"sum_tag\":{\"enum\":[\"unit\"],\"type\":\"string\"}},\"required\":[\"sum_tag\"],\"title\":\"unit\",\"type\":\"object\"}],\"title\":\"sum_type\",\"type\":\"object\"}"
    , testCase "CustomInstances" $
        testToSchema @CustomInstances "{\"description\":\"Description for CustomInstances\",\"example\":{\"tag\":\"custom\",\"v1\":10,\"v2\":true},\"oneOf\":[{\"description\":\"CustomData description\",\"properties\":{\"tag\":{\"enum\":[\"custom\"],\"type\":\"string\"}},\"required\":[\"tag\"],\"title\":\"custom\",\"type\":\"object\"},{\"properties\":{\"tag\":{\"enum\":[\"empty\"],\"type\":\"string\"}},\"required\":[\"tag\"],\"title\":\"empty\",\"type\":\"object\"}],\"title\":\"custom_instances\",\"type\":\"object\"}"
    , testCase "WrapperNamed" $
        testToSchema @(WrapperNamed Int)
          "{\"description\":\"WrapperNamed\",\"properties\":{\"inner\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"}},\"required\":[\"inner\"],\"title\":\"wrapper_named\",\"type\":\"object\"}"
    , testCase "NamedParam" $
        testToSchema @(NamedParam Int)
          "{\"description\":\"NamedParam\",\"properties\":{\"fixed\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"},\"inner\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"}},\"required\":[\"inner\",\"fixed\"],\"title\":\"named_param\",\"type\":\"object\"}"
    , testCase "SumParam" $
        testToSchema @(SumParam Int)
          "{\"description\":\"SumParam\",\"oneOf\":[{\"properties\":{\"sum_param_inner\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"},\"tag\":{\"enum\":[\"sum_param_a\"],\"type\":\"string\"}},\"required\":[\"tag\",\"sum_param_inner\"],\"title\":\"sum_param_a\",\"type\":\"object\"},{\"properties\":{\"sum_param_inner\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"},\"tag\":{\"enum\":[\"sum_param_b\"],\"type\":\"string\"}},\"required\":[\"tag\",\"sum_param_inner\"],\"title\":\"sum_param_b\",\"type\":\"object\"}],\"title\":\"sum_param\",\"type\":\"object\"}"
    , testCase "WithMaybeParam" $
        testToSchema @(WithMaybeParam Int)
          "{\"description\":\"WithMaybeParam\",\"properties\":{\"val\":{\"maximum\":9223372036854775807,\"minimum\":-9223372036854775808,\"type\":\"integer\"}},\"title\":\"with_maybe_param\",\"type\":\"object\"}"
    ]

namedSchemaTests :: TestTree
namedSchemaTests =
  testGroup
    "NamedSchema"
    [ testCase "UnmodifiedSchemaName" $ testNamedSchema @UnmodifiedSchemaName "UnmodifiedSchemaName"
    , testCase "ModifiedSchemaName" $ testNamedSchema @ModifiedSchemaName "modifiedschemaname"
    , testCase "SetSchemaName" $ testNamedSchema @SetSchemaName "NewSchemaName"
    ]

miscTests :: TestTree
miscTests =
  testGroup
    "options"
    [ testCase "omitNothingFields True" $
        encode (OmitNothingFields Nothing (Just Nothing) (Just (Just 5))) @?= "{\"world\":null,\"!\":5}"
    , testCase "omitNothingFields False" $
        encode (DontOmitNothingFields Nothing (Just Nothing) (Just (Just 5))) @?= "{\"hello\":null,\"world\":null,\"!\":5}"
    , testCase "omittedField FromJSON" $
        decode "{\"mandatory\":0}" @?= Just (MkCustomOmitted 0 omittedValue)
    , testCase "omittedField ToJSON" $
        encode (MkCustomOmitted 0 omittedValue) @?= "{\"mandatory\":0,\"omitted\":{\"a\":1,\"b\":true}}"
    ]
