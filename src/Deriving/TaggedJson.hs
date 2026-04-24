{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE CPP #-}

module Deriving.TaggedJson (
  GTaggedJSON (..),
  GUntaggedJSON (..),
  GTaggedJSON1 (..),
  GUntaggedJSON1 (..),
  ToKeyMap (toPairs, toSeries),
  SchemaDetails (..),
  HasTaggedOptions (..),
  TaggedOptions (..),
  defaultTaggedOptions,
  genericParseJSON,
  genericToJSON,
  genericToEncoding,
  genericToPairs,
  genericToSeries,
  genericDeclareNamedSchema,
  genericLiftToPairs,
  genericLiftToSeries,
  genericLiftToJSON,
  genericLiftToEncoding,
  genericLiftDeclareNamedSchema,
  -- re-export some Data.Aeson.Key definitions
  Key,
  Key.fromString,
)
where

import Control.Applicative
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types hiding (genericLiftToEncoding, genericLiftToJSON, genericParseJSON, genericToEncoding, genericToJSON)
import Data.Coerce
import Data.Kind
import Data.List (intercalate)
import Data.Maybe
import Data.OpenApi (OpenApiType (..), Schema (..), ToSchema (..))
import Data.OpenApi qualified as OpenApi
import Data.OpenApi.Declare
import Data.Text (Text)
import Data.Text qualified as T
import Data.Typeable
import GHC.Generics
import GHC.TypeLits
import Optics hiding (to)

-- This is due to a breaking change introduced in insert-ordered-containers-0.3.0
-- More info are available here:
--   https://github.com/biocad/openapi3/pull/119
--   https://github.com/erikd/insert-ordered-containers/pull/8
--
#if !MIN_VERSION_openapi3(3,2,5)
import Data.HashMap.Strict.InsOrd qualified as HMSI
#else
import Data.HashMap.Strict.InsOrd.Compat qualified as HMSI
#endif

-- * Serialization options

data TaggedOptions = TaggedOptions
  { fieldLabelModifier :: String -> String
  , constructorTagModifier :: String -> String
  , datatypeNameModifier :: String -> String
  , omitNothingFields :: Bool
  -- ^ only affects the ToKeyMap, ToJSON instances
  , tagDescription :: Text -> Maybe Text
  }
  deriving stock (Generic)

defaultTaggedOptions :: TaggedOptions
defaultTaggedOptions =
  TaggedOptions
    { fieldLabelModifier = id
    , constructorTagModifier = id
    , datatypeNameModifier = id
    , omitNothingFields = False
    , tagDescription = const Nothing
    }

class HasTaggedOptions a where
  taggedOptions :: TaggedOptions

-- * Newtypes

{- | Newtype for deriving 'ToJSON', 'FromJSON', 'ToSchema', 'ToKeyMap'
with a tagged (discriminated) representation.
-}
newtype GTaggedJSON (key :: Symbol) opts a = GTaggedJSON {unwrap :: a}

-- | Like 'GTaggedJSON' but uses 'Generic1' instead of 'Generic'.
newtype GTaggedJSON1 (key :: Symbol) opts f a = GTaggedJSON1 {unwrap :: f a}

{- | Newtype for deriving 'ToJSON', 'FromJSON', 'ToSchema', 'ToKeyMap'
without a tag field.
-}
newtype GUntaggedJSON opts a = GUntaggedJSON {unwrap :: a}

-- | Like 'GUntaggedJSON' but uses 'Generic1' instead of 'Generic'.
newtype GUntaggedJSON1 opts f a = GUntaggedJSON1 {unwrap :: f a}

-- * ToJSON deriving

{- | Class `ToKeyMap` is used to produce a key-value map out of an object.

It is very similar to `ToJSON`, with the difference that it produces a key-value map,
instead of Aeson.Value, which is a more general type. This allows us to add tags
to the map, which would not always be possible with Aeson.Value.

`ToKeyMap` must be present for all sum constructor arguments to derive
`ToJSON` via `GTaggedJSON`.

`ToKeyMap` Can be automatically derived via `GTaggedJSON`.
-}
class ToKeyMap a where
  toPairs :: a -> [Pair]
  toSeries :: a -> Series

-- GTaggedJSON instances

instance (style ~ GTaggedJSON key opts, HasTaggedOptions opts, Generic a, GSerializeRecords style Pair (Rep a), GSerializeRecords style Series (Rep a)) => ToKeyMap (GTaggedJSON key opts a) where
  toPairs = genericToPairs @style (taggedOptions @opts) . (.unwrap)
  toSeries = genericToSeries @style (taggedOptions @opts) . (.unwrap)

instance (ToKeyMap (GTaggedJSON key opts a)) => ToJSON (GTaggedJSON key opts a) where
  toJSON = object . toPairs
  toEncoding = pairs . toSeries

-- GUntaggedJSON instances

instance (style ~ GUntaggedJSON opts, HasTaggedOptions opts, Generic a, GSerializeRecords style Pair (Rep a), GSerializeRecords style Series (Rep a)) => ToKeyMap (GUntaggedJSON opts a) where
  toPairs = genericToPairs @style (taggedOptions @opts) . (.unwrap)
  toSeries = genericToSeries @style (taggedOptions @opts) . (.unwrap)

instance (ToKeyMap (GUntaggedJSON opts a)) => ToJSON (GUntaggedJSON opts a) where
  toJSON = object . toPairs
  toEncoding = pairs . toSeries

-- GTaggedJSON1 instances

instance (style ~ GTaggedJSON1 key opts f, HasTaggedOptions opts, Generic1 f, ToJSON a, GSerializeRecords style Pair (Rep1 f), GSerializeRecords style Series (Rep1 f)) => ToKeyMap (GTaggedJSON1 key opts f a) where
  toPairs = genericLiftToPairs @style (taggedOptions @opts) . (.unwrap)
  toSeries = genericLiftToSeries @style (taggedOptions @opts) . (.unwrap)

instance (ToKeyMap (GTaggedJSON1 key opts f a)) => ToJSON (GTaggedJSON1 key opts f a) where
  toJSON = object . toPairs
  toEncoding = pairs . toSeries

-- GUntaggedJSON1 instances

instance (ToKeyMap (GUntaggedJSON1 opts f a)) => ToJSON (GUntaggedJSON1 opts f a) where
  toJSON = object . toPairs
  toEncoding = pairs . toSeries

instance (style ~ GUntaggedJSON1 opts f, HasTaggedOptions opts, Generic1 f, ToJSON a, GSerializeRecords style Pair (Rep1 f), GSerializeRecords style Series (Rep1 f)) => ToKeyMap (GUntaggedJSON1 opts f a) where
  toPairs = genericLiftToPairs @style (taggedOptions @opts) . (.unwrap)
  toSeries = genericLiftToSeries @style (taggedOptions @opts) . (.unwrap)

genericToPairs :: forall style a. (GSerializeRecords style Pair (Rep a), Generic a) => TaggedOptions -> a -> [Pair]
genericToPairs opts = gSerializeRecords @style @Pair opts . from @a @GTaggedJSONParam

genericToSeries :: forall style a. (GSerializeRecords style Series (Rep a), Generic a) => TaggedOptions -> a -> Series
genericToSeries opts = gSerializeRecords @style @Series opts . from @a @GTaggedJSONParam

genericToJSON :: forall style a. (GSerializeRecords style Pair (Rep a), Generic a) => TaggedOptions -> a -> Value
genericToJSON opts = object . genericToPairs @style @a opts

genericToEncoding :: forall style a. (GSerializeRecords style Series (Rep a), Generic a) => TaggedOptions -> a -> Encoding
genericToEncoding opts = pairs . genericToSeries @style @a opts

genericLiftToPairs :: forall style f a. (GSerializeRecords style Pair (Rep1 f), Generic1 f, ToJSON a) => TaggedOptions -> f a -> [Pair]
genericLiftToPairs opts = gSerializeRecords @style @Pair opts . from1

genericLiftToSeries :: forall style f a. (GSerializeRecords style Series (Rep1 f), Generic1 f, ToJSON a) => TaggedOptions -> f a -> Series
genericLiftToSeries opts = gSerializeRecords @style @Series opts . from1

genericLiftToJSON :: forall style f a. (GSerializeRecords style Pair (Rep1 f), Generic1 f, ToJSON a) => TaggedOptions -> f a -> Value
genericLiftToJSON opts = object . genericLiftToPairs @style @f @a opts

genericLiftToEncoding :: forall style f a. (GSerializeRecords style Series (Rep1 f), Generic1 f, ToJSON a) => TaggedOptions -> f a -> Encoding
genericLiftToEncoding opts = pairs . genericLiftToSeries @style @f @a opts

{- | Class responsible for serializing the Generic/Generic1 type into a key-value
map used to build the final object by `ToJSON`.

The method-level `ToJSON a` constraint is consumed by the `Par1` and
`Rec1 Maybe` leaf instances (Generic1 only). It is satisfied but unused
for the `Generic` path, where the phantom type is instantiated to
`GTaggedJSONParam`.
-}
class GSerializeRecords style serialization (f :: Type -> Type) where
  gSerializeRecords :: (ToJSON a) => TaggedOptions -> f a -> SerializationType serialization

-- | Sum type, with tags
instance (GSerializeRecords style s a) => GSerializeRecords style s (D1 m a) where
  gSerializeRecords opts (M1 c) = gSerializeRecords @style @s opts c

-- | Sum type constructor - GTaggedJSON variant: emits the discriminator field.
instance (style ~ GTaggedJSON key opts, Monoid (SerializationType s), SerializationKind s, Constructor m, GSerializeRecords style s a, KnownSymbol key) => GSerializeRecords (GTaggedJSON key opts) s (C1 m a) where
  gSerializeRecords opts c = mkTagPair @key @s @m opts <> gSerializeRecords @style @s opts (unM1 c)

-- | Sum type constructor - GTaggedJSON1 variant: emits the discriminator field.
instance (style ~ GTaggedJSON1 key opts f, Monoid (SerializationType s), SerializationKind s, Constructor m, GSerializeRecords style s a, KnownSymbol key) => GSerializeRecords (GTaggedJSON1 key opts f) s (C1 m a) where
  gSerializeRecords opts c = mkTagPair @key @s @m opts <> gSerializeRecords @style @s opts (unM1 c)

-- | Sum type constructor - GUntaggedJSON variant: no discriminator field.
instance (style ~ GUntaggedJSON opts, GSerializeRecords style s a) => GSerializeRecords (GUntaggedJSON opts) s (C1 m a) where
  gSerializeRecords opts c = gSerializeRecords @style @s opts (unM1 c)

-- | Sum type constructor - GUntaggedJSON1 variant: no discriminator field.
instance (style ~ GUntaggedJSON1 opts f, GSerializeRecords style s a) => GSerializeRecords (GUntaggedJSON1 opts f) s (C1 m a) where
  gSerializeRecords opts c = gSerializeRecords @style @s opts (unM1 c)

instance (style ~ GTaggedJSON key opts, GSerializeRecords style s a, GSerializeRecords style s b) => GSerializeRecords (GTaggedJSON key opts) s (a :+: b) where
  gSerializeRecords opts = \case
    L1 x -> gSerializeRecords @style @s opts x
    R1 x -> gSerializeRecords @style @s opts x

instance (style ~ GTaggedJSON1 key opts f, GSerializeRecords style s a, GSerializeRecords style s b) => GSerializeRecords (GTaggedJSON1 key opts f) s (a :+: b) where
  gSerializeRecords opts = \case
    L1 x -> gSerializeRecords @style @s opts x
    R1 x -> gSerializeRecords @style @s opts x

instance (Monoid (SerializationType s), GSerializeRecords style s a, GSerializeRecords style s b) => GSerializeRecords style s (a :*: b) where
  gSerializeRecords opts (a :*: b) = gSerializeRecords @style @s opts a <> gSerializeRecords @style @s opts b

instance (Monoid (SerializationType s)) => GSerializeRecords style s U1 where
  gSerializeRecords _options U1 = mempty

-- Rec0 (concrete field) instances --

instance (SerializationKind s, ToKeyMap a) => GSerializeRecords style s (S1 ('MetaSel 'Nothing u s' d) (Rec0 a)) where
  gSerializeRecords _options (M1 (K1 x)) = mkPairs @s x

instance (SerializationKind s, KnownSymbol selectorName, ToJSON a) => GSerializeRecords style s (S1 ('MetaSel ('Just selectorName) u s' d) (Rec0 a)) where
  gSerializeRecords opts selector = mkPair @s selectorKey selectorVal
   where
    selectorKey :: Key
    selectorKey = fieldKey @selectorName opts
    selectorVal :: a
    selectorVal = unK1 (unM1 selector)

instance {-# OVERLAPPING #-} (SerializationKind s, KnownSymbol selectorName, ToJSON a, Monoid (SerializationType s)) => GSerializeRecords style s (S1 ('MetaSel ('Just selectorName) u s' d) (Rec0 (Maybe a))) where
  gSerializeRecords opts selector =
    if opts.omitNothingFields && isNothing selectorVal
      then mempty
      else mkPair @s selectorKey selectorVal
   where
    selectorKey :: Key
    selectorKey = fieldKey @selectorName opts
    selectorVal :: Maybe a
    selectorVal = unK1 (unM1 selector)

{- | For `Par1` instances (Generic1 only).

NB: selector-less Par1 (i.e. 'newtype T a = T a') is not supported,
as it's hazy what this means in a tagged/untagged context. The whole point of
having `Generic1` is to support unary wrappers around polymorphic payloads.
Use a named field ('newtype W a = W { inner :: a }') instead.
-}
type Generic1WithoutSelectorErrorMessage =
  'Text "TaggedJSON: Generic1 instances require a selector field to differentiate contents."

instance (TypeError Generic1WithoutSelectorErrorMessage) => GSerializeRecords style s (S1 ('MetaSel Nothing u s' d) Par1) where
  gSerializeRecords :: TaggedOptions -> S1 ('MetaSel Nothing u s' d) Par1 a -> SerializationType s
  gSerializeRecords _options = generic1NoSelectorError

instance (SerializationKind s, KnownSymbol selectorName) => GSerializeRecords style s (S1 ('MetaSel ('Just selectorName) u s' d) Par1) where
  gSerializeRecords :: forall a. (ToJSON a) => TaggedOptions -> S1 ('MetaSel ('Just selectorName) u s' d) Par1 a -> SerializationType s
  gSerializeRecords opts selector = mkPair @s selectorKey selectorVal
   where
    selectorKey :: Key
    selectorKey = fieldKey @selectorName opts
    selectorVal :: a
    selectorVal = unPar1 (unM1 selector)

{- | 'Rec1 Maybe' is handled specifically so that 'omitNothingFields' applies to
fields of type 'Maybe a' (the type parameter).
-}
instance {-# OVERLAPPING #-} (SerializationKind s, KnownSymbol selectorName, Monoid (SerializationType s)) => GSerializeRecords style s (S1 ('MetaSel ('Just selectorName) u s' d) (Rec1 Maybe)) where
  gSerializeRecords :: forall a. (ToJSON a) => TaggedOptions -> S1 ('MetaSel ('Just selectorName) u s' d) (Rec1 Maybe) a -> SerializationType s
  gSerializeRecords opts selector =
    if opts.omitNothingFields && isNothing selectorVal
      then mempty
      else mkPair @s selectorKey selectorVal
   where
    selectorKey :: Key
    selectorKey = fieldKey @selectorName opts
    selectorVal :: Maybe a
    selectorVal = unRec1 (unM1 selector)

-- * FromJSON deriving

{- | Automatic deriving of `FromJSON` via `GTaggedJSON`.

`FromJSON` must be present for all sum constructor arguments.
-}
genericParseJSON :: forall style a. (Generic a, GParseRecords style (Rep a)) => TaggedOptions -> Value -> Parser a
genericParseJSON opts = withObject "Object" $ \jsonObject ->
  to <$> do
    let context = ParsingContext {expectedTagValue = Nothing, jsonObject}
    case gParseRecords @style @(Rep a) @GTaggedJSONParam opts context of
      Just parser -> parser
      Nothing -> error "unreachable"

instance (Generic a, HasTaggedOptions opts, GParseRecords (GTaggedJSON key opts) (Rep a)) => FromJSON (GTaggedJSON key opts a) where
  parseJSON = coerce (genericParseJSON @(GTaggedJSON key opts) (taggedOptions @opts) :: Value -> Parser a)

instance (Generic a, HasTaggedOptions opts, GParseRecords (GUntaggedJSON opts) (Rep a)) => FromJSON (GUntaggedJSON opts a) where
  parseJSON = coerce (genericParseJSON @(GUntaggedJSON opts) (taggedOptions @opts) :: Value -> Parser a)

-- | Values that must be passed along when traversing the generic tree
data ParsingContext = ParsingContext
  { expectedTagValue :: Maybe String
  , jsonObject :: Object
  }

-- | Generically parse JSON.
class GParseRecords style (f :: Type -> Type) where
  gParseRecords :: (FromJSON a) => TaggedOptions -> ParsingContext -> Maybe (Parser (f a))

unsafeTaggedParser :: forall style (key :: Symbol) (f :: Type -> Type) a. (GParseRecords style f, KnownSymbol key, FromJSON a, GetConstructorNames f) => TaggedOptions -> ParsingContext -> Parser (f a)
unsafeTaggedParser opts context = do
  let tagKey = mkTagKey @key
  tagVal <- context.jsonObject .:? tagKey
  case gParseRecords @style @f opts (context {expectedTagValue = tagVal}) of
    Just parser -> parser
    Nothing ->
      fail $
        "encountered tag "
          <> show (Key.toString tagKey)
          <> " with value "
          <> show' tagVal
          <> "; expected one of: "
          <> intercalate ", " (show . opts.constructorTagModifier <$> getConstructorNames @f)
 where
  -- TODO: Improve error message
  show' :: Maybe String -> String
  show' = \case Nothing -> "Nothing"; Just k -> show k

-- | Sum type, with tags - GTaggedJSON variant
instance (style ~ GTaggedJSON key opts, GParseRecords style a, GetConstructorNames a, KnownSymbol key) => GParseRecords (GTaggedJSON key opts) (D1 m a) where
  gParseRecords opts context = Just . fmap M1 $ unsafeTaggedParser @style @key @a opts context

-- | Sum type, with tags - GTaggedJSON1 variant
instance (style ~ GTaggedJSON1 key opts f, GParseRecords style a, GetConstructorNames a, KnownSymbol key) => GParseRecords (GTaggedJSON1 key opts f) (D1 m a) where
  gParseRecords opts context = Just . fmap M1 $ unsafeTaggedParser @style @key @a opts context

unsafeUntaggedParser :: forall style (f :: Type -> Type) a. (GParseRecords style f, FromJSON a) => TaggedOptions -> ParsingContext -> Parser (f a)
unsafeUntaggedParser opts context = case gParseRecords @style @f opts context of
  Just parser -> parser
  Nothing -> error "unreachable"

-- | Untagged variant - passes through without looking up a tag field (GUntaggedJSON)
instance (style ~ GUntaggedJSON opts, GParseRecords style a) => GParseRecords (GUntaggedJSON opts) (D1 m a) where
  gParseRecords opts context = Just . fmap M1 $ unsafeUntaggedParser @style @a opts context

-- | Untagged variant - passes through without looking up a tag field (GUntaggedJSON1)
instance (style ~ GUntaggedJSON1 opts f, GParseRecords style a) => GParseRecords (GUntaggedJSON1 opts f) (D1 m a) where
  gParseRecords opts context = Just . fmap M1 $ unsafeUntaggedParser @style @a opts context

-- | Sum type constructor - GTaggedJSON variant
instance (style ~ GTaggedJSON key opts, Constructor m, GParseRecords style a) => GParseRecords (GTaggedJSON key opts) (C1 m a) where
  gParseRecords opts context =
    if context.expectedTagValue == Just (constructorName @m opts)
      then fmap M1 <$> gParseRecords @style @a opts context
      else Nothing

-- | Sum type constructor - GTaggedJSON1 variant
instance (style ~ GTaggedJSON1 key opts f, Constructor m, GParseRecords style a) => GParseRecords (GTaggedJSON1 key opts f) (C1 m a) where
  gParseRecords opts context =
    if context.expectedTagValue == Just (constructorName @m opts)
      then fmap M1 <$> gParseRecords @style @a opts context
      else Nothing

-- | Sum type constructor - GUntaggedJSON variant: always matches
instance (style ~ GUntaggedJSON opts, GParseRecords style a) => GParseRecords (GUntaggedJSON opts) (C1 m a) where
  gParseRecords opts context = fmap M1 <$> gParseRecords @style @a opts context

-- | Sum type constructor - GUntaggedJSON1 variant: always matches
instance (style ~ GUntaggedJSON1 opts f, GParseRecords style a) => GParseRecords (GUntaggedJSON1 opts f) (C1 m a) where
  gParseRecords opts context = fmap M1 <$> gParseRecords @style @a opts context

instance (style ~ GTaggedJSON key opts, GParseRecords style a, GParseRecords style b) => GParseRecords (GTaggedJSON key opts) (a :+: b) where
  gParseRecords opts context =
    (fmap L1 <$> gParseRecords @style @a opts context) <|> (fmap R1 <$> gParseRecords @style @b opts context)

instance (style ~ GTaggedJSON1 key opts f, GParseRecords style a, GParseRecords style b) => GParseRecords (GTaggedJSON1 key opts f) (a :+: b) where
  gParseRecords opts context =
    (fmap L1 <$> gParseRecords @style @a opts context) <|> (fmap R1 <$> gParseRecords @style @b opts context)

instance (GParseRecords style a, GParseRecords style b) => GParseRecords style (a :*: b) where
  gParseRecords opts context = do
    x <- gParseRecords @style opts context
    y <- gParseRecords @style opts context
    pure $ (:*:) <$> x <*> y

instance GParseRecords style U1 where
  gParseRecords _options _context = pure $ pure U1

-- Rec0 (concrete field) instances --

instance (FromJSON a) => GParseRecords style (S1 ('MetaSel 'Nothing u s' d) (Rec0 a)) where
  gParseRecords _options context = Just $ M1 . K1 <$> parseJSON (Object context.jsonObject)

instance {-# OVERLAPPING #-} (KnownSymbol selectorName, FromJSON a) => GParseRecords style (S1 ('MetaSel ('Just selectorName) u s' d) (Rec0 (Maybe a))) where
  gParseRecords opts context = Just $ M1 . K1 <$> context.jsonObject .:? selectorKey
   where
    selectorKey = fieldKey @selectorName opts

instance (KnownSymbol selectorName, FromJSON a) => GParseRecords style (S1 ('MetaSel ('Just selectorName) u s' d) (Rec0 a)) where
  gParseRecords opts context = Just $ M1 . K1 <$> applyOmittedField selectorKey context.jsonObject (context.jsonObject .: selectorKey)
   where
    selectorKey = fieldKey @selectorName opts

instance (TypeError Generic1WithoutSelectorErrorMessage) => GParseRecords style (S1 ('MetaSel 'Nothing u s' d) Par1) where
  gParseRecords = generic1NoSelectorError

instance (KnownSymbol selectorName) => GParseRecords style (S1 ('MetaSel ('Just selectorName) u s' d) Par1) where
  gParseRecords :: forall a. (FromJSON a) => TaggedOptions -> ParsingContext -> Maybe (Parser (S1 ('MetaSel ('Just selectorName) u s' d) Par1 a))
  gParseRecords opts context = Just $ M1 . Par1 <$> applyOmittedField @a selectorKey context.jsonObject (context.jsonObject .: selectorKey)
   where
    selectorKey = fieldKey @selectorName opts

-- 'Rec1 Maybe' is handled specifically for optional fields ('Maybe a').
instance {-# OVERLAPPING #-} (KnownSymbol selectorName) => GParseRecords style (S1 ('MetaSel ('Just selectorName) u s' d) (Rec1 Maybe)) where
  gParseRecords opts context = Just $ M1 . Rec1 <$> context.jsonObject .:? selectorKey
   where
    selectorKey = fieldKey @selectorName opts

-- * FromJSON deriving for GTaggedJSON1 and GUntaggedJSON1 (Generic1 path)

genericParseJSON1 :: forall style (f :: Type -> Type) a. (Generic1 f, FromJSON a, GParseRecords style (Rep1 f)) => TaggedOptions -> Value -> Parser (f a)
genericParseJSON1 opts = withObject "Object" $ \jsonObject ->
  to1 <$> do
    let context = ParsingContext {expectedTagValue = Nothing, jsonObject}
    case gParseRecords @style @(Rep1 f) opts context of
      Just parser -> parser
      Nothing -> error "unreachable"

genericTaggedParseJSON1 :: forall key opts f a. (Generic1 f, FromJSON a, GParseRecords (GTaggedJSON1 key opts f) (Rep1 f)) => TaggedOptions -> Value -> Parser (GTaggedJSON1 key opts f a)
genericTaggedParseJSON1 opts = fmap GTaggedJSON1 . genericParseJSON1 @(GTaggedJSON1 key opts f) opts

genericUntaggedParseJSON1 :: forall opts f a. (Generic1 f, FromJSON a, GParseRecords (GUntaggedJSON1 opts f) (Rep1 f)) => TaggedOptions -> Value -> Parser (GUntaggedJSON1 opts f a)
genericUntaggedParseJSON1 opts = fmap GUntaggedJSON1 . genericParseJSON1 @(GUntaggedJSON1 opts f) opts

instance (Generic1 f, FromJSON a, HasTaggedOptions opts, GParseRecords (GTaggedJSON1 key opts f) (Rep1 f)) => FromJSON (GTaggedJSON1 key opts f a) where
  parseJSON = genericTaggedParseJSON1 (taggedOptions @opts)

instance (Generic1 f, FromJSON a, HasTaggedOptions opts, GParseRecords (GUntaggedJSON1 opts f) (Rep1 f)) => FromJSON (GUntaggedJSON1 opts f a) where
  parseJSON = genericUntaggedParseJSON1 (taggedOptions @opts)

-- * ToSchema deriving

-- | Set custom properties for the `Schema` derived via `GTaggedJSON`.
class SchemaDetails a where
  schemaName :: Maybe Text
  schemaName = Nothing

  schemaDescription :: Maybe Text
  schemaDescription = Nothing

  schemaExample :: Maybe a
  schemaExample = Nothing

  schemaDefault :: Maybe a
  schemaDefault = Nothing

  -- | Modify the derived `Schema` arbitrarily.
  schemaCustomize :: Schema -> Schema
  schemaCustomize = id

  schemaTagDescription :: Text -> Maybe Text
  schemaTagDescription = const Nothing

{- | Automatic deriving of `ToSchema` via `GTaggedJSON`.

`ToSchema` must be present for all sum constructor arguments.
-}
genericDeclareNamedSchema :: forall style a. (GToSchema style (Rep a), GetDataName (Rep a), ToJSON a, SchemaDetails a) => TaggedOptions -> Proxy a -> Declare (OpenApi.Definitions Schema) OpenApi.NamedSchema
genericDeclareNamedSchema opts _proxy = do
  let name = fromMaybe (T.pack . opts.datatypeNameModifier $ getDataName @(Rep a)) (schemaName @a)
  schema <- genSchema @style @(Rep a) (Proxy @GTaggedJSONParam) $ opts & #tagDescription .~ schemaTagDescription @a
  pure . OpenApi.NamedSchema (Just name) . schemaCustomize @a $
    schema
      & #type ?~ OpenApiObject
      & #title ?~ name
      & #description .~ schemaDescription @a
      & #example .~ fmap toJSON (schemaExample @a)
      & #default .~ fmap toJSON (schemaDefault @a)

instance (style ~ GTaggedJSON key opts, Typeable (style a), HasTaggedOptions opts, SchemaDetails a, ToJSON a, GetDataName (Rep a), GToSchema style (Rep a)) => ToSchema (GTaggedJSON key opts a) where
  declareNamedSchema _ = genericDeclareNamedSchema @style (taggedOptions @opts) (Proxy @a)

instance (style ~ GUntaggedJSON opts, Typeable (style a), HasTaggedOptions opts, SchemaDetails a, ToJSON a, GetDataName (Rep a), GToSchema style (Rep a)) => ToSchema (GUntaggedJSON opts a) where
  declareNamedSchema _ = genericDeclareNamedSchema @style (taggedOptions @opts) (Proxy @a)

{- | Generically derive a JSON `Schema`.

The `Proxy a` argument and `ToSchema a` method constraint are consumed by
the `Par1` and `Rec1 Maybe` leaf instances (Generic1 only). For the
`Generic` path the proxy is `Proxy @GTaggedJSONParam`, which is never
inspected because `Rep a` never contains `Par1` or `Rec1` leaves.
-}
class GToSchema style (f :: Type -> Type) where
  genSchema :: (ToSchema a) => Proxy a -> TaggedOptions -> Declare (OpenApi.Definitions Schema) Schema

-- | Sum type, with tags
instance (GToSchema style a) => GToSchema style (D1 m a) where
  genSchema = genSchema @style @a

constructorName :: forall (m :: Meta). (Constructor m) => TaggedOptions -> String
constructorName opts = opts.constructorTagModifier $ conName (metaInfo @m)

constructorSchema :: forall (m :: Meta). (Constructor m) => TaggedOptions -> Key -> Schema -> Schema
constructorSchema opts key schema' =
  schema'
    & #type ?~ OpenApiObject
    & #title ?~ constName
    & over #required (tagKeyStr :)
    & over #properties (HMSI.union $ HMSI.singleton tagKeyStr tagSchema)
 where
  tagKeyStr :: Text
  tagKeyStr = Key.toText key
  constName :: Text
  constName = T.pack $ constructorName @m opts
  tagSchema :: OpenApi.Referenced Schema
  tagSchema =
    OpenApi.Inline $
      mempty
        & #type ?~ OpenApiString
        & #enum ?~ [String constName]
        & #description .~ opts.tagDescription constName

-- | Single-constructor GTaggedJSON variant: adds tag info to the schema.
instance {-# OVERLAPPING #-} (style ~ GTaggedJSON key opts, Constructor m, GToSchema style a, KnownSymbol key) => GToSchema (GTaggedJSON key opts) (D1 _m (C1 m a)) where
  genSchema proxy opts = do
    childSchema <- genSchema @style @a proxy opts
    pure $ constructorSchema @m opts (mkTagKey @key) childSchema

-- | Single-constructor GTaggedJSON1 variant: adds tag info to the schema.
instance {-# OVERLAPPING #-} (style ~ GTaggedJSON1 key opts f, Constructor m, GToSchema style a, KnownSymbol key) => GToSchema (GTaggedJSON1 key opts f) (D1 _m (C1 m a)) where
  genSchema proxy opts = do
    childSchema <- genSchema @style @a proxy opts
    pure $ constructorSchema @m opts (mkTagKey @key) childSchema

-- | Single-constructor GUntaggedJSON variant: returns child schema as-is.
instance {-# OVERLAPPING #-} (style ~ GUntaggedJSON opts, GToSchema style a) => GToSchema (GUntaggedJSON opts) (D1 _m (C1 m a)) where
  genSchema = genSchema @style @a

-- | Single-constructor GUntaggedJSON1 variant: returns child schema as-is.
instance {-# OVERLAPPING #-} (style ~ GUntaggedJSON1 opts f, GToSchema style a) => GToSchema (GUntaggedJSON1 opts f) (D1 _m (C1 m a)) where
  genSchema = genSchema @style @a

-- | Multi-constructor GTaggedJSON variant.
instance (style ~ GTaggedJSON key opts, m ~ 'MetaCons n f s, Constructor m, GToSchema style a, KnownSymbol key) => GToSchema (GTaggedJSON key opts) (C1 m a) where
  genSchema proxy opts = do
    childSchema <- genSchema @style @a proxy opts
    pure $ mempty & #oneOf ?~ [OpenApi.Inline $ constructorSchema @m opts (mkTagKey @key) childSchema]

-- | Multi-constructor GTaggedJSON1 variant.
instance (style ~ GTaggedJSON1 key opts f, m ~ 'MetaCons n fixity s, Constructor m, GToSchema style a, KnownSymbol key) => GToSchema (GTaggedJSON1 key opts f) (C1 m a) where
  genSchema proxy opts = do
    childSchema <- genSchema @style @a proxy opts
    pure $ mempty & #oneOf ?~ [OpenApi.Inline $ constructorSchema @m opts (mkTagKey @key) childSchema]

instance (style ~ GTaggedJSON key opts, GToSchema style a, GToSchema style b) => GToSchema (GTaggedJSON key opts) (a :+: b) where
  genSchema proxy opts = do
    schemaL <- genSchema @style @a proxy opts
    schemaR <- genSchema @style @b proxy opts
    pure $ mempty & #oneOf ?~ fromMaybe [] (schemaL ^. #oneOf <> schemaR ^. #oneOf)

instance (style ~ GTaggedJSON1 key opts f, GToSchema style a, GToSchema style b) => GToSchema (GTaggedJSON1 key opts f) (a :+: b) where
  genSchema proxy opts = do
    schemaL <- genSchema @style @a proxy opts
    schemaR <- genSchema @style @b proxy opts
    pure $ mempty & #oneOf ?~ fromMaybe [] (schemaL ^. #oneOf <> schemaR ^. #oneOf)

instance (GToSchema style a, GToSchema style b) => GToSchema style (a :*: b) where
  genSchema proxy opts = do
    schemaA <- genSchema @style @a proxy opts
    schemaB <- genSchema @style @b proxy opts
    pure $ schemaA <> schemaB

instance GToSchema style U1 where
  genSchema _ _ = pure mempty

-- Rec0 (concrete field) instances --

instance (ToSchema a) => GToSchema style (S1 ('MetaSel 'Nothing u s' d) (Rec0 a)) where
  genSchema _ _ = OpenApi.declareSchema (Proxy @a)

instance {-# OVERLAPPABLE #-} (KnownSymbol selectorName, ToSchema a) => GToSchema style (S1 ('MetaSel ('Just selectorName) u s' d) (Rec0 a)) where
  genSchema _ opts = do
    value <- OpenApi.declareSchemaRef (Proxy @a)
    let schema = OpenApi.toSchema (Proxy @a)
        fields = [selectorKey | isNothing (schema ^. #default)]
    pure $ mempty & #properties .~ HMSI.singleton selectorKey value & #required .~ fields
   where
    selectorKey = Key.toText $ fieldKey @selectorName opts

instance {-# OVERLAPPING #-} (KnownSymbol selectorName, ToSchema a) => GToSchema style (S1 ('MetaSel ('Just selectorName) u s' d) (Rec0 (Maybe a))) where
  genSchema _ opts = do
    value <- OpenApi.declareSchemaRef (Proxy @a)
    pure $ mempty & #properties .~ HMSI.singleton selectorKey value
   where
    selectorKey = Key.toText $ fieldKey @selectorName opts

instance (TypeError Generic1WithoutSelectorErrorMessage) => GToSchema style (S1 ('MetaSel 'Nothing u s' d) Par1) where
  genSchema _ _ = generic1NoSelectorError

instance (KnownSymbol selectorName) => GToSchema style (S1 ('MetaSel ('Just selectorName) u s' d) Par1) where
  genSchema proxy opts = do
    value <- OpenApi.declareSchemaRef proxy
    let schema = OpenApi.toSchema proxy
        fields = [selectorKey | isNothing (schema ^. #default)]
    pure $ mempty & #properties .~ HMSI.singleton selectorKey value & #required .~ fields
   where
    selectorKey = Key.toText $ fieldKey @selectorName opts

-- 'Rec1 Maybe' is handled specifically for optional fields ('Maybe a').
instance {-# OVERLAPPING #-} (KnownSymbol selectorName) => GToSchema style (S1 ('MetaSel ('Just selectorName) u s' d) (Rec1 Maybe)) where
  genSchema proxy opts = do
    value <- OpenApi.declareSchemaRef proxy
    pure $ mempty & #properties .~ HMSI.singleton selectorKey value
   where
    selectorKey = Key.toText $ fieldKey @selectorName opts

-- * ToSchema deriving for GTaggedJSON1 and GUntaggedJSON1 (Generic1 path)

genericLiftDeclareNamedSchema :: forall gstyle1 f a b. (b ~ f a, GToSchema gstyle1 (Rep1 f), GetDataName (Rep1 f), ToJSON b, ToSchema a, SchemaDetails b) => TaggedOptions -> Proxy a -> Declare (OpenApi.Definitions Schema) OpenApi.NamedSchema
genericLiftDeclareNamedSchema opts _proxy = do
  let name = fromMaybe (T.pack . opts.datatypeNameModifier $ getDataName @(Rep1 f)) (schemaName @b)
  schema <- genSchema @gstyle1 @(Rep1 f) (Proxy @a) $ opts & #tagDescription .~ schemaTagDescription @b
  pure . OpenApi.NamedSchema (Just name) . schemaCustomize @b $
    schema
      & #type ?~ OpenApiObject
      & #title ?~ name
      & #description .~ schemaDescription @b
      & #example .~ fmap toJSON (schemaExample @b)
      & #default .~ fmap toJSON (schemaDefault @b)

instance (style ~ GTaggedJSON1 key opts f, Typeable (style a), HasTaggedOptions opts, GToSchema style (Rep1 f), GetDataName (Rep1 f), ToJSON (f a), ToSchema a, SchemaDetails (f a)) => ToSchema (GTaggedJSON1 key opts f a) where
  declareNamedSchema _ = genericLiftDeclareNamedSchema @style @f (taggedOptions @opts) (Proxy @a)

instance (style ~ GUntaggedJSON1 opts f, Typeable (style a), HasTaggedOptions opts, GToSchema style (Rep1 f), GetDataName (Rep1 f), ToJSON (f a), ToSchema a, SchemaDetails (f a)) => ToSchema (GUntaggedJSON1 opts f a) where
  declareNamedSchema _ = genericLiftDeclareNamedSchema @style @f (taggedOptions @opts) (Proxy @a)

-- * Internal functions, classes and instances

mkTagKey :: forall key. (KnownSymbol key) => Key
mkTagKey = Key.fromString $ symbolVal (Proxy @key)

mkTagPair :: forall key s (m :: Meta). (KnownSymbol key, SerializationKind s, Constructor m) => TaggedOptions -> SerializationType s
mkTagPair opts = mkPair @s (mkTagKey @key) (T.pack $ constructorName @m opts)

-- | Derive the JSON key for a named selector field given a set of options.
fieldKey :: forall selectorName. (KnownSymbol selectorName) => TaggedOptions -> Key
fieldKey opts = Key.fromString . opts.fieldLabelModifier $ symbolVal (Proxy @selectorName)

{- | Apply a default value from 'omittedField' when the key is absent, or
run the given parser otherwise.
-}
applyOmittedField :: forall a. (FromJSON a) => Key -> Object -> Parser a -> Parser a
applyOmittedField key jsonObject parser = case omittedField @a of
  Just def | not (key `KeyMap.member` jsonObject) -> pure def
  _otherwise -> parser

{- | Runtime counterpart of 'Generic1WithoutSelectorErrorMessage'.
Never actually reached because 'TypeError' halts compilation, but GHC
requires a complete instance body.
-}
generic1NoSelectorError :: a
generic1NoSelectorError = error "TaggedJSON: Generic1 instances require a selector field to differentiate contents."

{- | Uninhabited sentinel type used as the phantom parameter of @Rep a p@ when
driving 'GSerializeRecords', 'GParseRecords', and 'GToSchema' from the
'Generic' path.  Its instances are never called because @Rep a@ never
contains 'Par1' or 'Rec1' leaves.
-}
data GTaggedJSONParam

instance ToJSON GTaggedJSONParam where
  toJSON = \case {}

instance FromJSON GTaggedJSONParam where
  parseJSON _ = fail "GTaggedJSONParam: unreachable"

instance ToSchema GTaggedJSONParam where
  declareNamedSchema _ = pure $ OpenApi.NamedSchema Nothing mempty

{- | Because the `aeson` library has two ways of serializing (either
`toJSON` or `toEncoding`) we have to have a way of doing both. This class
helps with that.

`SerializationKind` serves as target type and additive function into the
target type.
-}
class SerializationKind a where
  type SerializationType a :: Type
  mkPair :: (ToJSON b) => Key -> b -> SerializationType a
  mkPairs :: (ToKeyMap b) => b -> SerializationType a

instance SerializationKind Pair where
  type SerializationType Pair = [Pair]
  mkPair key value = [key .= value]
  mkPairs = toPairs

instance SerializationKind Series where
  type SerializationType Series = Series
  mkPair key value = key .= value
  mkPairs = toSeries

class GetConstructorNames (f :: Type -> Type) where
  getConstructorNames :: [String]

instance (GetConstructorNames a, GetConstructorNames b) => GetConstructorNames (a :+: b) where
  getConstructorNames = getConstructorNames @a <> getConstructorNames @b

instance (Constructor m) => GetConstructorNames (C1 m a) where
  getConstructorNames = [conName (metaInfo @m)]

class GetDataName (f :: Type -> Type) where
  getDataName :: String

instance (Datatype m) => GetDataName (D1 m a) where
  getDataName = datatypeName (metaInfo @m)

-- swap m and i types
metaInfo :: forall m i f p. M1 i m f p
metaInfo = undefined
