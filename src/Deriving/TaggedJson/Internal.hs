{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE CPP #-}

{- | Runtime support shared by both derivation strategies,
"Deriving.TaggedJson" and "Deriving.TaggedJson.TH".

Instances produced either way agree on the classes defined here, so a type
whose instances come from Template Haskell can be nested inside one derived
via 'Deriving.TaggedJson.GTagged', and the other way round.

This module is not part of the public API and does not follow the PVP.
-}
module Deriving.TaggedJson.Internal (
  -- * Serialization options
  TaggedOptions (..),
  defaultTaggedOptions,
  NameOptions (..),
  defaultNameOptions,
  NameStyle (..),
  applyNameOptions,

  -- * ToJSON support
  ToKeyMap (..),

  -- * ToSchema support
  SchemaDetails (..),
  TagDescription,
  taggedNamedSchema,
  constructorSchema,
  propertySchema,
  distributePropertiesOverOneOf,

  -- * FromJSON support
  applyOmittedField,
) where

import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types
import Data.Char (isUpper, toLower, toUpper)
import Data.List (stripPrefix)
import Data.Maybe
import Data.OpenApi (OpenApiType (..), Schema (..))
import Data.OpenApi qualified as OpenApi
import Data.Text (Text)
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

{- | How a Haskell name is re-spelled in JSON, once 'NameOptions' has stripped
any affixes.

'SnakeCase' and 'KebabCase' only ever insert separators, so they are total and
round-trippable.  'CamelCase' and 'PascalCase' have to recombine words, which
means they cannot recover the original spelling of a name containing a run of
capitals - see 'nameWords'.
-}
data NameStyle
  = -- | Leave the name as it is.
    AsIs
  | -- | @objectWithTag@ -> @object_with_tag@
    SnakeCase
  | -- | @objectWithTag@ -> @object-with-tag@
    KebabCase
  | -- | @object_with_tag@ -> @objectWithTag@
    CamelCase
  | -- | @object_with_tag@ -> @ObjectWithTag@
    PascalCase
  | -- | @ObjectWithTag@ -> @objectwithtag@
    LowerCase
  | -- | @ObjectWithTag@ -> @OBJECTWITHTAG@
    UpperCase
  deriving stock (Eq, Show)

{- | How to derive the JSON spelling of one class of Haskell names: record
selectors, constructor names or datatype names.

'prefix' is stripped first, then 'suffix', and 'style' is applied to whatever
remains.  Stripping is total: an affix that is not present leaves the name
unchanged.
-}
data NameOptions = NameOptions
  { prefix :: String
  -- ^ stripped from the start of the name, when present
  , suffix :: String
  -- ^ stripped from the end of the name, when present
  , style :: NameStyle
  }
  deriving stock (Eq, Show)

-- | Strip nothing, change nothing.
defaultNameOptions :: NameOptions
defaultNameOptions =
  NameOptions
    { prefix = ""
    , suffix = ""
    , style = AsIs
    }

data TaggedOptions = TaggedOptions
  { fieldLabel :: NameOptions
  , constructorTag :: NameOptions
  , datatypeName :: NameOptions
  , omitNothingFields :: Bool
  -- ^ only affects the ToKeyMap, ToJSON instances
  }
  deriving stock (Eq, Show)

defaultTaggedOptions :: TaggedOptions
defaultTaggedOptions =
  TaggedOptions
    { fieldLabel = defaultNameOptions
    , constructorTag = defaultNameOptions
    , datatypeName = defaultNameOptions
    , omitNothingFields = False
    }

-- | Derive the JSON spelling of a Haskell name.
applyNameOptions :: NameOptions -> String -> String
applyNameOptions opts = applyNameStyle opts.style . dropSuffix opts.suffix . dropPrefix opts.prefix
 where
  dropPrefix :: String -> String -> String
  dropPrefix "" name = name
  dropPrefix affix name = fromMaybe name $ stripPrefix affix name

  -- The empty case is worth its own equation: the general one reverses the
  -- name twice, and most options strip no suffix at all.
  dropSuffix :: String -> String -> String
  dropSuffix "" name = name
  dropSuffix affix name = maybe name reverse . stripPrefix (reverse affix) $ reverse name

applyNameStyle :: NameStyle -> String -> String
applyNameStyle = \case
  AsIs -> id
  SnakeCase -> camelTo2 '_'
  KebabCase -> camelTo2 '-'
  CamelCase -> camelCase
  PascalCase -> pascalCase
  LowerCase -> fmap toLower
  UpperCase -> fmap toUpper

{- | Split a name into words on @_@, @-@ and lower-to-upper boundaries.

A run of capitals counts as a single word, so @HTTPServer@ splits into
@["HTTPServer"]@ rather than @["HTTP", "Server"]@.
-}
nameWords :: String -> [String]
nameWords = filter (not . null) . go ""
 where
  go :: String -> String -> [String]
  go acc = \case
    [] -> [reverse acc]
    c : cs
      | c == '_' || c == '-' -> reverse acc : go "" cs
      | isUpper c, followsLower acc -> reverse acc : go [c] cs
      | otherwise -> go (c : acc) cs

  -- `acc` is reversed, so its head is the previously consumed character.
  followsLower :: String -> Bool
  followsLower = \case
    previous : _ -> not $ isUpper previous
    [] -> False

pascalCase :: String -> String
pascalCase = concatMap capitalize . nameWords
 where
  capitalize :: String -> String
  capitalize = \case
    [] -> []
    c : cs -> toUpper c : fmap toLower cs

camelCase :: String -> String
camelCase name = case pascalCase name of
  [] -> []
  c : cs -> toLower c : cs

-- * ToJSON support

{- | Class `ToKeyMap` is used to produce a key-value map out of an object.

It is very similar to `ToJSON`, with the difference that it produces a key-value map,
instead of Aeson.Value, which is a more general type. This allows us to add tags
to the map, which would not always be possible with Aeson.Value.

`ToKeyMap` must be present for all sum constructor arguments to derive
`ToJSON` via `GTagged`.

`ToKeyMap` Can be automatically derived via `GTagged`.
-}
class ToKeyMap a where
  toPairs :: a -> [Pair]
  toSeries :: a -> Series

-- * ToSchema support

-- | Set custom properties for the `Schema` derived via `GTagged`.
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

{- | Push every schema node's own object @properties@ (and @required@) down into
the leaves of its @oneOf@, so that each leaf carries the full field set:
ancestors first, then its own fields.

This is to ensure no node has both @properties@ and a @oneOf@ at the same time.
While both schemas are semantically equivalent, distributing the @properties@
over the @oneOf@s makes the generated schema render faithfully in renderers
such as Redoc: the order of object fields in the rendered page matches the
order of declaration in the Haskell record.
-}
distributePropertiesOverOneOf :: Schema -> Schema
distributePropertiesOverOneOf = go mempty []
 where
  go :: HMSI.InsOrdHashMap Text (OpenApi.Referenced Schema) -> [Text] -> Schema -> Schema
  go accProps accReq s = case s ^. #oneOf of
    Nothing ->
      s
        & #properties %~ (accProps <>)
        & #required %~ (accReq <>)
    Just branches ->
      s
        & #properties .~ mempty
        & #required .~ []
        & #oneOf
          ?~ fmap
            (fmap $ go (accProps <> s ^. #properties) (accReq <> s ^. #required))
            branches

{- | Description attached to each discriminator value in a generated schema.

Supplied by 'schemaTagDescription' and keyed by the tag as it appears in JSON,
that is, after 'constructorTag' has been applied to the constructor name.
-}
type TagDescription = Text -> Maybe Text

{- | Finish a derived schema: give it a name, apply the 'SchemaDetails' hooks
and push each node's properties down into its @oneOf@ branches.
-}
taggedNamedSchema :: forall a. (ToJSON a, SchemaDetails a) => Text -> Schema -> OpenApi.NamedSchema
taggedNamedSchema derivedName schema =
  OpenApi.NamedSchema (Just name) . schemaCustomize @a . distributePropertiesOverOneOf $
    schema
      & #type ?~ OpenApiObject
      & #title ?~ name
      & #description .~ schemaDescription @a
      & #example .~ fmap toJSON (schemaExample @a)
      & #default .~ fmap toJSON (schemaDefault @a)
 where
  name :: Text
  name = fromMaybe derivedName (schemaName @a)

{- | Add the discriminator property for one constructor to its schema, and
title the schema with the tag value.
-}
constructorSchema :: Text -> TagDescription -> Key -> Schema -> Schema
constructorSchema tagValue tagDescription key schema =
  schema
    & #type ?~ OpenApiObject
    & #title ?~ tagValue
    & over #required (tagKey :)
    & over #properties (HMSI.union $ HMSI.singleton tagKey tagSchema)
 where
  tagKey :: Text
  tagKey = Key.toText key
  tagSchema :: OpenApi.Referenced Schema
  tagSchema =
    OpenApi.Inline $
      mempty
        & #type ?~ OpenApiString
        & #enum ?~ [String tagValue]
        & #description .~ tagDescription tagValue

-- | A schema holding a single, possibly required, property.
propertySchema :: Text -> Bool -> OpenApi.Referenced Schema -> Schema
propertySchema key isRequired value =
  mempty
    & #properties .~ HMSI.singleton key value
    & #required .~ [key | isRequired]

-- * FromJSON support

{- | Apply a default value from 'omittedField' when the key is absent, or
run the given parser otherwise.
-}
applyOmittedField :: forall a. (FromJSON a) => Key -> Object -> Parser a -> Parser a
applyOmittedField key jsonObject parser = case omittedField @a of
  Just def | not (key `KeyMap.member` jsonObject) -> pure def
  _otherwise -> parser
