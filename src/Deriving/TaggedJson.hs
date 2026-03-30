{-# LANGUAGE AllowAmbiguousTypes #-}

module Deriving.TaggedJson
  ( GTaggedJSON (..)
  , ToKeyMap (toSeries, toPairs)
  , SchemaDetails (..)
  , HasTaggedOptions (..)
  , TaggedOptions (..)
  , defaultTaggedOptions
  -- re-export Data.Aeson.Key definitions
  , Key
  , Key.fromString
  )
where

import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types
import Control.Applicative
import Data.HashMap.Strict.InsOrd qualified as HMSI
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

-- * Serialization options

data TaggedOptions = TaggedOptions
  { tagKey :: Maybe Key
  -- ^ no tag is needed for product types
  , fieldLabelModifier :: String -> String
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
    { tagKey = Nothing
    , fieldLabelModifier = id
    , constructorTagModifier = id
    , datatypeNameModifier = id
    , omitNothingFields = False
    , tagDescription = const Nothing
    }

class HasTaggedOptions a where
  taggedOptions :: TaggedOptions

-- | Newtype used for deriving the following classes:
--
--   - `ToJSON`, `FromJSON`, `ToSchema`, `ToKeyMap`
--
-- Deriving these classes results in a flat tagged representation
-- of the data type.
--
-- The parameter `prefix` is the prefix that is stripped from the record names
-- and constructor names while serializing and deserializing.
--
-- All record names are converted to snake_case before serialization.
--
-- For usage examples, see the tests.
-- @
newtype GTaggedJSON opts a = GTaggedJSON {unGTaggedJSON :: a}

-- * ToJSON deriving

-- | Class `ToKeyMap` is used to produce a key-value map out of an object.
--
-- It is very similar to `ToJSON`, with the difference that it produces a key-value map,
-- instead of Aeson.Value, which is a more general type. This allows us to add tags
-- to the map, which would not always be possible with Aeson.Value.
--
-- `ToKeyMap` must be present for all sum constructor arguments to derive
-- `ToJSON` via `GTaggedJSON`.
--
-- `ToKeyMap` Can be automatically derived via `GTaggedJSON`.
class ToKeyMap a where
  toSeries :: a -> Series
  toPairs :: a -> [Pair]

instance ToKeyMap (GTaggedJSON opts a) => ToJSON (GTaggedJSON opts a) where
  toJSON = object . toPairs
  toEncoding = pairs . toSeries

instance (Generic a, GSerializeRecords opts Pair (Rep a), GSerializeRecords opts Series (Rep a)) => ToKeyMap (GTaggedJSON opts a) where
  toSeries = gSerializeRecords @opts @Series . from . (.unGTaggedJSON)
  toPairs = gSerializeRecords @opts @Pair . from . (.unGTaggedJSON)

-- | Class responsible for serializing the Generic type into a key-value map
-- that is then used to build the final object by `ToJSON`.
class HasTaggedOptions opts => GSerializeRecords opts serialization (f :: Type -> Type) where
  gSerializeRecords :: f a -> SerializationType serialization

-- | Sum type, with tags
instance GSerializeRecords opts s a => GSerializeRecords opts s (D1 m a) where
  gSerializeRecords (M1 c) = gSerializeRecords @opts @s c

-- | Sum type constructor
instance (Monoid (SerializationType s), SerializationKind s, Constructor m, GSerializeRecords opts s a) => GSerializeRecords opts s (C1 m a) where
  gSerializeRecords c = tagged <> gSerializeRecords @opts @s (unM1 c)
    where
      opts :: TaggedOptions
      opts = taggedOptions @opts
      tagged :: SerializationType s
      tagged = case opts.tagKey of
        Nothing -> mempty
        Just key -> mkPair @s key (T.pack $ constructorName @m opts)

type OptionsWithKey t prefix tag = t (prefix :: Symbol) ('Just tag :: Maybe Symbol)

instance (HasTaggedOptions (OptionsWithKey t prefix tag), opts ~ OptionsWithKey t prefix tag, GSerializeRecords opts s a, GSerializeRecords opts s b) => GSerializeRecords (OptionsWithKey t prefix tag) s (a :+: b) where
  gSerializeRecords = \case
    L1 x -> gSerializeRecords @opts @s x
    R1 x -> gSerializeRecords @opts @s x

type OptionsWithoutKey c prefix = c (prefix :: Symbol) ('Nothing :: Maybe Symbol)

type SumWithoutKeyErrorMessage =
  'Text "TaggedJSON: datatypes with multiple data constructors require a tagKey."

instance (opts ~ OptionsWithoutKey t prefix, HasTaggedOptions opts, TypeError SumWithoutKeyErrorMessage) => GSerializeRecords (OptionsWithoutKey t prefix) s (a :+: b) where
  gSerializeRecords = undefined

instance (Semigroup (SerializationType s), GSerializeRecords opts s a, GSerializeRecords opts s b) => GSerializeRecords opts s (a :*: b) where
  gSerializeRecords (a :*: b) = gSerializeRecords @opts @s a <> gSerializeRecords @opts @s b

instance (HasTaggedOptions opts, Monoid (SerializationType s)) => GSerializeRecords opts s U1 where
  gSerializeRecords U1 = mempty

instance (HasTaggedOptions opts, SerializationKind s, ToKeyMap a) => GSerializeRecords opts s (S1 ('MetaSel 'Nothing u s' d) (Rec0 a)) where
  gSerializeRecords (M1 (K1 x)) = mkPairs @s x

instance (HasTaggedOptions opts, SerializationKind s, KnownSymbol selectorName, ToJSON a) => GSerializeRecords opts s (S1 ('MetaSel ('Just selectorName) u s' d) (Rec0 a)) where
  gSerializeRecords selector = mkPair @s selectorKey selectorVal
    where
      opts :: TaggedOptions
      opts = taggedOptions @opts
      selectorKey :: Key
      selectorKey = Key.fromString . opts.fieldLabelModifier $ symbolVal (Proxy @selectorName)
      selectorVal :: a
      selectorVal = unK1 (unM1 selector)

instance {-# OVERLAPPING #-} (HasTaggedOptions opts, SerializationKind s, KnownSymbol selectorName, ToJSON a, Monoid (SerializationType s)) => GSerializeRecords opts s (S1 ('MetaSel ('Just selectorName) u s' d) (Rec0 (Maybe a))) where
  gSerializeRecords selector =
    if opts.omitNothingFields && isNothing selectorVal
      then mempty
      else mkPair @s selectorKey selectorVal
    where
      opts :: TaggedOptions
      opts = taggedOptions @opts
      selectorKey :: Key
      selectorKey = Key.fromString . opts.fieldLabelModifier $ symbolVal (Proxy @selectorName)
      selectorVal :: Maybe a
      selectorVal = unK1 (unM1 selector)

-- * FromJSON deriving

-- | Automatic deriving of `FromJSON` via `GTaggedJSON`.
--
-- `FromJSON` must be present for all sum constructor arguments.
instance (Generic a, HasTaggedOptions opts, GParseRecords (Rep a)) => FromJSON (GTaggedJSON opts a) where
  parseJSON = withObject "Object" $ \obj ->
    GTaggedJSON . to <$> do
      let context = ParsingContext (taggedOptions @opts) Nothing obj
      case gParseRecords context of
        Just a -> a
        Nothing -> error "unreachable" -- TODO: error in a different way?

-- | Values that must be passed along when traversing the generic tree
data ParsingContext = ParsingContext
  { opts :: TaggedOptions
  , expectedTagValue :: Maybe String
  , obj :: Object
  }

-- | Generically parse JSON
class GParseRecords (f :: Type -> Type) where
  gParseRecords :: ParsingContext -> Maybe (Parser (f a))

-- | Sum type, with tags
instance (GParseRecords a, GetConstructorNames a) => GParseRecords (D1 m a) where
  gParseRecords ctx = Just $ do
    tagVal <- case ctx.opts.tagKey of
      Nothing -> pure Nothing
      Just k -> ctx.obj .:? k
    case gParseRecords @a ctx {expectedTagValue = tagVal} of
      Just a -> M1 <$> a
      Nothing ->
        fail $
          "encountered tag "
            <> show' (T.unpack . Key.toText <$> ctx.opts.tagKey)
            <> " with value "
            <> show' tagVal
            <> "; expected one of: "
            <> intercalate ", " (show . ctx.opts.constructorTagModifier <$> getConstructorNames @a)
    where
      -- TODO: Improve error message
      show' :: Maybe String -> String
      show' = \case Nothing -> "Nothing"; Just k -> show k

-- | Sum type constructor
instance (Constructor m, GParseRecords a) => GParseRecords (C1 m a) where
  gParseRecords ctx =
    if ctx.expectedTagValue == Just (constructorName @m ctx.opts) || isNothing ctx.opts.tagKey
      then fmap M1 <$> gParseRecords @a ctx
      else Nothing

instance (GParseRecords a, GParseRecords b) => GParseRecords (a :+: b) where
  gParseRecords ctx =
    (fmap L1 <$> gParseRecords @a ctx) <|> (fmap R1 <$> gParseRecords @b ctx)

instance (GParseRecords a, GParseRecords b) => GParseRecords (a :*: b) where
  gParseRecords ctx = do
    x <- gParseRecords ctx
    y <- gParseRecords ctx
    pure $ (:*:) <$> x <*> y

instance GParseRecords U1 where
  gParseRecords _ = pure $ pure U1

instance FromJSON a => GParseRecords (S1 ('MetaSel 'Nothing u s' d) (Rec0 a)) where
  gParseRecords ctx = Just $ M1 . K1 <$> parseJSON @a (Object ctx.obj)

instance {-# OVERLAPPING #-} (KnownSymbol selectorName, FromJSON a) => GParseRecords (S1 ('MetaSel ('Just selectorName) u s' d) (Rec0 (Maybe a))) where
  gParseRecords ctx = Just $ M1 . K1 <$> ctx.obj .:? selectorKey
    where
      selectorKey :: Key
      selectorKey = Key.fromString . ctx.opts.fieldLabelModifier $ symbolVal (Proxy @selectorName)

instance (KnownSymbol selectorName, FromJSON a) => GParseRecords (S1 ('MetaSel ('Just selectorName) u s' d) (Rec0 a)) where
  gParseRecords ctx = Just $ M1 . K1 <$> handleMissingKey (ctx.obj .: selectorKey)
    where
      selectorKey :: Key
      selectorKey = Key.fromString . ctx.opts.fieldLabelModifier $ symbolVal (Proxy @selectorName)

      handleMissingKey :: Parser a -> Parser a
      handleMissingKey p = case omittedField of
        Just def | not (selectorKey `KeyMap.member` ctx.obj) -> pure def
        _otherwise -> p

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

-- | Automatic deriving of `ToSchema` via `GTaggedJSON`.
--
-- `ToSchema` must be present for all sum constructor arguments.
instance (Typeable (GTaggedJSON opts a), HasTaggedOptions opts, SchemaDetails a, ToJSON a, GetDataName (Rep a), GToSchema (Rep a)) => ToSchema (GTaggedJSON opts a) where
  declareNamedSchema _ = do
    let name = fromMaybe (T.pack . opts.datatypeNameModifier $ getDataName @(Rep a)) (schemaName @a)
    schema <- genSchema @(Rep a) $ opts & #tagDescription .~ schemaTagDescription @a
    pure . OpenApi.NamedSchema (Just name) . schemaCustomize @a $
      schema
        & #type ?~ OpenApiObject
        & #title ?~ name
        & #description .~ schemaDescription @a
        & #example .~ fmap toJSON (schemaExample @a)
        & #default .~ fmap toJSON (schemaDefault @a)
    where
      opts :: TaggedOptions
      opts = taggedOptions @opts

class GToSchema (f :: Type -> Type) where
  genSchema :: TaggedOptions -> Declare (OpenApi.Definitions Schema) Schema

-- | Sum type, with tags
instance GToSchema a => GToSchema (D1 m a) where
  genSchema = genSchema @a

constructorName :: forall (m :: Meta). Constructor m => TaggedOptions -> String
constructorName opts = opts.constructorTagModifier $ conName (metaInfo @m)

constructorSchema :: forall (m :: Meta). Constructor m => TaggedOptions -> Key -> Schema -> Schema
constructorSchema opts tagKey schema' =
  schema'
    & #type ?~ OpenApiObject
    & #title ?~ constName
    & over #required (tagKeyStr :)
    & over #properties (HMSI.union $ HMSI.singleton tagKeyStr tagSchema)
  where
    tagKeyStr :: Text
    tagKeyStr = Key.toText tagKey
    constName :: Text
    constName = T.pack $ constructorName @m opts
    tagSchema :: OpenApi.Referenced Schema
    tagSchema =
      OpenApi.Inline $
        mempty
          & #type ?~ OpenApiString
          & #enum ?~ [String constName]
          & #description .~ opts.tagDescription constName

instance {-# OVERLAPPING #-} (Constructor m, GToSchema a) => GToSchema (D1 _m (C1 m a)) where
  genSchema opts = do
    childSchema <- genSchema @a opts
    pure $ case opts.tagKey of
      Nothing -> childSchema
      Just key -> constructorSchema @m opts key childSchema

-- | Sum type constructor
instance (m ~ 'MetaCons n f s, Constructor m, GToSchema a) => GToSchema (C1 m a) where
  genSchema opts = do
    childSchema <- genSchema @a opts
    pure $ case opts.tagKey of
      Nothing -> mempty
      Just key -> mempty & #oneOf ?~ [OpenApi.Inline $ constructorSchema @m opts key childSchema]

instance (GToSchema a, GToSchema b) => GToSchema (a :+: b) where
  genSchema opts = do
    schemaL <- genSchema @a opts
    schemaR <- genSchema @b opts
    pure $ mempty & #oneOf ?~ fromMaybe [] (schemaL ^. #oneOf <> schemaR ^. #oneOf)

instance (GToSchema a, GToSchema b) => GToSchema (a :*: b) where
  genSchema opts = do
    schemaA <- genSchema @a opts
    schemaB <- genSchema @b opts
    pure $ schemaA <> schemaB

instance GToSchema U1 where
  genSchema _ = pure mempty

instance ToSchema a => GToSchema (S1 ('MetaSel 'Nothing u s' d) (Rec0 a)) where
  genSchema _ = OpenApi.declareSchema (Proxy @a)

instance {-# OVERLAPPABLE #-} (KnownSymbol selectorName, ToSchema a) => GToSchema (S1 ('MetaSel ('Just selectorName) u s' d) (Rec0 a)) where
  genSchema opts = do
    value <- OpenApi.declareSchemaRef (Proxy @a)
    let schema = OpenApi.toSchema (Proxy @a)
        fields = [selectorKey | isNothing (schema ^. #default)]
    pure $ mempty & #properties .~ HMSI.singleton selectorKey value & #required .~ fields
    where
      selectorKey :: Text
      selectorKey = T.pack . opts.fieldLabelModifier $ symbolVal (Proxy @selectorName)

instance {-# OVERLAPPING #-} (KnownSymbol selectorName, ToSchema a) => GToSchema (S1 ('MetaSel ('Just selectorName) u s' d) (Rec0 (Maybe a))) where
  genSchema opts = do
    value <- OpenApi.declareSchemaRef (Proxy @a)
    pure $ mempty & #properties .~ HMSI.singleton selectorKey value
    where
      selectorKey :: Text
      selectorKey = T.pack . opts.fieldLabelModifier $ symbolVal (Proxy @selectorName)

-- * Internal functions, classes and instances

-- | Because the `aeson` library has two ways of serializing (either
-- `toJSON` or `toEncoding`) we have to have a way of doing both. This class
-- helps with that.
--
-- `SerializationKind` serves as target type and additive function into the
-- target type.
class SerializationKind a where
  type SerializationType a :: Type
  mkPair :: ToJSON b => Key -> b -> SerializationType a
  mkPairs :: ToKeyMap b => b -> SerializationType a

instance SerializationKind Series where
  type SerializationType Series = Series
  mkPair key value = key .= value
  mkPairs = toSeries

instance SerializationKind Pair where
  type SerializationType Pair = [Pair]
  mkPair key value = [key .= value]
  mkPairs = toPairs

class GetConstructorNames (f :: Type -> Type) where
  getConstructorNames :: [String]

instance (GetConstructorNames a, GetConstructorNames b) => GetConstructorNames (a :+: b) where
  getConstructorNames = getConstructorNames @a <> getConstructorNames @b

instance Constructor m => GetConstructorNames (C1 m a) where
  getConstructorNames = [conName (metaInfo @m)]

class GetDataName (f :: Type -> Type) where
  getDataName :: String

instance Datatype m => GetDataName (D1 m a) where
  getDataName = datatypeName (metaInfo @m)

-- swap m and i types
metaInfo :: forall m i f p. M1 i m f p
metaInfo = undefined
