{-# LANGUAGE TemplateHaskell #-}

{- | Derive the same flat, explicitly-tagged JSON representation as
"Deriving.TaggedJson", but with Template Haskell instead of @DerivingVia@.

@
data Command
  = Forward Distance
  | Turn Turn
  deriving stock (Eq, Show)

\$(deriveTagged [DeriveToJSON, DeriveFromJSON] "command" commandOptions ''Command)
@

The generated instances agree with the ones @DerivingVia@ produces, so you can
mix the two strategies within one schema.

The splice runs at compile time, so it also reads the 'TaggedOptions' at
compile time. Every JSON key and tag value becomes a string literal in the
generated code. The options value must therefore come from another module, or
from a declaration group above the splice.
-}
module Deriving.TaggedJson.TH (
  -- * Derivation
  TaggedClass (..),
  deriveTagged,
  deriveUntagged,

  -- * Serialization options
  TaggedOptions (..),
  defaultTaggedOptions,
  NameOptions (..),
  defaultNameOptions,
  NameStyle (..),

  -- * Classes the generated instances rely on
  ToKeyMap (..),
  SchemaDetails (..),
) where

import Control.Monad (unless, when)
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types
import Data.List (intercalate, nub)
import Data.Maybe
import Data.OpenApi (ToSchema (..))
import Data.OpenApi qualified as OpenApi
import Data.Proxy
import Data.Text qualified as T
import Data.Typeable (Typeable)
import Deriving.TaggedJson.Internal
import Language.Haskell.TH
import Language.Haskell.TH.Datatype
import Optics hiding (to)

-- * Public interface

-- | Which instances the splice generates.
data TaggedClass
  = DeriveToKeyMap
  | DeriveToJSON
  | DeriveFromJSON
  | -- | requires a `SchemaDetails` instance for the type
    DeriveToSchema
  deriving stock (Eq, Show)

{- | Derive the given classes with a tagged representation, that is, one with a
discriminator field.

The first argument is the JSON key that holds the constructor tag.
-}
deriveTagged :: [TaggedClass] -> String -> TaggedOptions -> Name -> Q [Dec]
deriveTagged classes tagKey = derive classes (Just tagKey)

{- | Derive the given classes without a discriminator field.

Only a type with one constructor works this way. A sum type cannot tell its
constructors apart without a tag.
-}
deriveUntagged :: [TaggedClass] -> TaggedOptions -> Name -> Q [Dec]
deriveUntagged classes = derive classes Nothing

derive :: [TaggedClass] -> Maybe String -> TaggedOptions -> Name -> Q [Dec]
derive classes tagKey opts typeName = do
  spec <- analyse tagKey opts typeName
  traverse (generate spec) (nub classes)

generate :: TypeSpec -> TaggedClass -> Q Dec
generate spec = \case
  DeriveToKeyMap -> toKeyMapInstance spec
  DeriveToJSON -> toJSONInstance spec
  DeriveFromJSON -> fromJSONInstance spec
  DeriveToSchema -> toSchemaInstance spec

-- * What the splice learns about the type

data FieldSpec = FieldSpec
  { key :: Maybe String
  -- ^ the JSON key, or `Nothing` for a positional field
  , fieldType :: Type
  , maybeInner :: Maybe Type
  -- ^ `Just` the argument when the field is a `Maybe`
  }

data ConSpec = ConSpec
  { name :: Name
  , tag :: String
  -- ^ the tag value, as it appears in JSON
  , fields :: [FieldSpec]
  }

data TypeSpec = TypeSpec
  { instanceType :: Type
  -- ^ the type to write instances for, e.g. @T a@
  , vars :: [Name]
  , tagKey :: Maybe String
  , schemaName :: String
  , cons :: [ConSpec]
  , omitNothingFields :: Bool
  }

analyse :: Maybe String -> TaggedOptions -> Name -> Q TypeSpec
analyse tagKey opts typeName = do
  info <- reifyDatatype typeName
  let instTypes = stripSig <$> datatypeInstTypes info
      typeVars = [var | VarT var <- instTypes]
  unless (length typeVars == length instTypes) . fail $
    prefix <> "cannot derive for a partially applied or kind-annotated instantiation of " <> show (nameBase typeName) <> "."
  constructors <- traverse (conSpec opts) (datatypeCons info)
  when (isNothing tagKey && length constructors > 1) . fail $
    prefix
      <> show (nameBase typeName)
      <> " has "
      <> show (length constructors)
      <> " constructors, which cannot be told apart without a tag; use deriveTagged instead of deriveUntagged."
  pure
    TypeSpec
      { instanceType = foldl AppT (ConT (datatypeName info)) instTypes
      , vars = typeVars
      , tagKey
      , schemaName = applyNameOptions opts.datatypeName . nameBase $ datatypeName info
      , cons = constructors
      , omitNothingFields = opts.omitNothingFields
      }
 where
  stripSig :: Type -> Type
  stripSig = \case
    SigT ty _ -> stripSig ty
    ty -> ty

conSpec :: TaggedOptions -> ConstructorInfo -> Q ConSpec
conSpec opts info = do
  unless (null (constructorVars info) && null (constructorContext info)) . fail $
    prefix <> "constructor " <> show (nameBase (constructorName info)) <> " is existential, which is not supported."
  fieldTypes <- traverse resolveTypeSynonyms (constructorFields info)
  pure
    ConSpec
      { name = constructorName info
      , tag = applyNameOptions opts.constructorTag . nameBase $ constructorName info
      , fields = zipWith fieldSpec (keysFor (length fieldTypes)) fieldTypes
      }
 where
  keysFor :: Int -> [Maybe String]
  keysFor arity = case constructorVariant info of
    RecordConstructor selectors -> Just . applyNameOptions opts.fieldLabel . nameBase <$> selectors
    _notARecord -> replicate arity Nothing

  fieldSpec :: Maybe String -> Type -> FieldSpec
  fieldSpec key fieldType = FieldSpec {key, fieldType, maybeInner = maybeArgument fieldType}

  maybeArgument :: Type -> Maybe Type
  maybeArgument = \case
    AppT (ConT con) argument | con == ''Maybe -> Just argument
    _notAMaybe -> Nothing

prefix :: String
prefix = "Deriving.TaggedJson.TH: "

-- * ToKeyMap and ToJSON

{- | The two ways `aeson` serializes an object. `ToKeyMap` exposes both, and
`ToJSON` uses them.
-}
data Target = AsPairs | AsSeries

target :: Target -> (Q Exp -> Q Exp -> Q Exp, Q Exp -> Q Exp)
target = \case
  AsPairs -> (\k v -> [|[$k .= $v]|], \field -> [|toPairs $field|])
  AsSeries -> (\k v -> [|$k .= $v|], \field -> [|toSeries $field|])

{- | One clause per constructor. Each clause writes the tag, when there is one,
and then each field in declaration order.
-}
serializeClauses :: TypeSpec -> Target -> (Q Exp -> Q Exp) -> [Q Clause]
serializeClauses spec kind wrap = conClause <$> spec.cons
 where
  (onePair, nested) = target kind

  conClause :: ConSpec -> Q Clause
  conClause con = do
    bindings <- traverse (const (newName "field")) con.fields
    clause [conP con.name (varP <$> bindings)] (normalB (wrap [|mconcat $(listE (tagPart <> zipWith fieldPart bindings con.fields))|])) []
   where
    tagPart :: [Q Exp]
    tagPart = case spec.tagKey of
      Nothing -> []
      Just tagKey -> [onePair (keyE tagKey) [|T.pack $(stringE con.tag)|]]

    fieldPart :: Name -> FieldSpec -> Q Exp
    fieldPart binding field = case field.key of
      Nothing -> nested (varE binding)
      Just key
        | spec.omitNothingFields
        , isJust field.maybeInner ->
            [|if isNothing $(varE binding) then mempty else $(onePair (keyE key) (varE binding))|]
        | otherwise -> onePair (keyE key) (varE binding)

toKeyMapInstance :: TypeSpec -> Q Dec
toKeyMapInstance spec =
  instanceFor
    spec
    ''ToKeyMap
    (constrainField ''ToJSON ''ToKeyMap)
    []
    [ funD 'toPairs (serializeClauses spec AsPairs id)
    , funD 'toSeries (serializeClauses spec AsSeries id)
    ]

toJSONInstance :: TypeSpec -> Q Dec
toJSONInstance spec =
  instanceFor
    spec
    ''ToJSON
    (constrainField ''ToJSON ''ToKeyMap)
    []
    [ funD 'toJSON (serializeClauses spec AsPairs (\pairs' -> [|object $pairs'|]))
    , funD 'toEncoding (serializeClauses spec AsSeries (\series -> [|pairs $series|]))
    ]

-- * FromJSON

fromJSONInstance :: TypeSpec -> Q Dec
fromJSONInstance spec =
  instanceFor spec ''FromJSON (constrainField ''FromJSON ''FromJSON) [] [funD 'parseJSON [parseClause]]
 where
  parseClause :: Q Clause
  parseClause = do
    -- The name starts with an underscore because an untagged constructor with
    -- no fields never reads the object. Generated code must not trigger
    -- -Wunused-matches in the module that calls the splice.
    object' <- newName "_object"
    clause [] (normalB [|withObject "Object" $(lamE [varP object'] (parseBody object'))|]) []

  parseBody :: Name -> Q Exp
  parseBody object' = case spec.tagKey of
    Just tagKey -> parseTagged spec object' tagKey
    Nothing -> case spec.cons of
      [con] -> parseCon object' con
      _multipleConstructors -> fail $ prefix <> "an untagged type must have exactly one constructor."

{- | Dispatch on the tag, then parse the matching constructor. The tag values
are literals, so this compiles to a plain @case@.
-}
parseTagged :: TypeSpec -> Name -> String -> Q Exp
parseTagged spec object' tagKey = do
  tag <- newName "tag"
  doE
    [ bindS (varP tag) (sigE [|$(varE object') .:? $(keyE tagKey)|] [t|Parser (Maybe String)|])
    , noBindS (caseE (varE tag) ((conAlt <$> spec.cons) <> [missingTagAlt, unknownTagAlt]))
    ]
 where
  conAlt :: ConSpec -> Q Match
  conAlt con = match (conP 'Just [litP (stringL con.tag)]) (normalB (parseCon object' con)) []

  missingTagAlt :: Q Match
  missingTagAlt = match (conP 'Nothing []) (normalB [|fail $(stringE missingTagMessage)|]) []

  unknownTagAlt :: Q Match
  unknownTagAlt = do
    value <- newName "value"
    match
      (conP 'Just [varP value])
      (normalB [|fail ($(stringE unknownTagPrefix) <> show $(varE value) <> $(stringE unknownTagSuffix))|])
      []

  missingTagMessage :: String
  missingTagMessage = "no tag with key " <> show tagKey

  unknownTagPrefix :: String
  unknownTagPrefix = "encountered tag " <> show tagKey <> " with value "

  unknownTagSuffix :: String
  unknownTagSuffix = "; expected one of: " <> intercalate ", " (show . (.tag) <$> spec.cons)

parseCon :: Name -> ConSpec -> Q Exp
parseCon object' con = foldl applyField [|pure $(conE con.name)|] con.fields
 where
  applyField :: Q Exp -> FieldSpec -> Q Exp
  applyField acc field = [|$acc <*> $(fieldParser field)|]

  fieldParser :: FieldSpec -> Q Exp
  fieldParser field = case field.key of
    Nothing -> [|parseJSON (Object $(varE object'))|]
    Just key
      | isJust field.maybeInner -> [|$(varE object') .:? $(keyE key)|]
      | otherwise -> [|applyOmittedField $(keyE key) $(varE object') ($(varE object') .: $(keyE key))|]

-- * ToSchema

toSchemaInstance :: TypeSpec -> Q Dec
toSchemaInstance spec =
  instanceFor spec ''ToSchema constrainSchemaField schemaContext [funD 'declareNamedSchema [schemaClause]]
 where
  schemaClause :: Q Clause
  schemaClause =
    clause
      [wildP]
      (normalB [|$(appTypeE [|taggedNamedSchema|] (pure spec.instanceType)) (T.pack $(stringE spec.schemaName)) <$> $schemaBody|])
      []

  schemaBody :: Q Exp
  schemaBody = case spec.cons of
    [con] -> conSchema spec con
    branches ->
      [|
        do
          alternatives <- sequence $(listE (conSchema spec <$> branches))
          pure $ mempty & #oneOf ?~ fmap OpenApi.Inline alternatives
        |]

  -- `taggedNamedSchema` reads the `ToJSON` and `SchemaDetails` instances of
  -- the type. The `ToSchema` class of openapi3 also has a `Typeable`
  -- superclass.
  schemaContext :: [Q Type]
  schemaContext
    | null spec.vars = []
    | otherwise =
        [conT ''Typeable `appT` varT var | var <- spec.vars]
          <> [conT cls `appT` pure spec.instanceType | cls <- [''ToJSON, ''SchemaDetails]]

-- | The schema of one constructor, with its discriminator property when tagged.
conSchema :: TypeSpec -> ConSpec -> Q Exp
conSchema spec con = case spec.tagKey of
  Nothing -> fieldsSchema
  Just tagKey ->
    [|
      constructorSchema
        (T.pack $(stringE con.tag))
        $(appTypeE [|schemaTagDescription|] (pure spec.instanceType))
        $(keyE tagKey)
        <$> $fieldsSchema
      |]
 where
  fieldsSchema :: Q Exp
  fieldsSchema = [|fmap mconcat (sequence $(listE (fieldSchema <$> con.fields)))|]

fieldSchema :: FieldSpec -> Q Exp
fieldSchema field = case field.key of
  Nothing -> [|OpenApi.declareSchema $(proxyE field.fieldType)|]
  Just key -> case field.maybeInner of
    -- An optional field is never required. It carries the schema of its argument.
    Just argument -> [|propertySchema (T.pack $(stringE key)) False <$> OpenApi.declareSchemaRef $(proxyE argument)|]
    Nothing ->
      [|
        propertySchema (T.pack $(stringE key)) (isNothing (OpenApi.toSchema $(proxyE field.fieldType) ^. #default))
          <$> OpenApi.declareSchemaRef $(proxyE field.fieldType)
        |]

-- * Instance heads

{- | Build an instance. Constrain every field type that mentions one of the
type variables of the datatype.
-}
instanceFor :: TypeSpec -> Name -> (FieldSpec -> [Type]) -> [Q Type] -> [Q Dec] -> Q Dec
instanceFor spec cls fieldConstraints extraContext =
  instanceD (cxt (extraContext <> (pure <$> fieldContext))) (conT cls `appT` pure spec.instanceType)
 where
  fieldContext :: [Type]
  fieldContext = nub $ do
    con <- spec.cons
    field <- con.fields
    constraint <- fieldConstraints field
    [constraint | any (`elem` spec.vars) (freeVariables constraint)]

{- | The generated code writes a named field through `ToJSON`. It splices a
positional field into the surrounding object through `ToKeyMap`.
-}
constrainField :: Name -> Name -> FieldSpec -> [Type]
constrainField named positional field = case field.key of
  Nothing -> [ConT positional `AppT` field.fieldType]
  Just _named -> [ConT named `AppT` namedFieldType field]

-- | The generated code inlines a positional field whole. It writes a named field key by key.
constrainSchemaField :: FieldSpec -> [Type]
constrainSchemaField field = case field.key of
  Nothing -> [ConT ''ToSchema `AppT` field.fieldType]
  Just _named -> [ConT ''ToSchema `AppT` namedFieldType field]

{- | The type that a named field is read and written at.

`.:?`, `.=` and `declareSchemaRef` all act on the argument of an optional
field. A field of type @Maybe a@ therefore needs a constraint on @a@, not on
@Maybe a@.
-}
namedFieldType :: FieldSpec -> Type
namedFieldType field = fromMaybe field.fieldType field.maybeInner

-- * Small expression helpers

keyE :: String -> Q Exp
keyE key = [|Key.fromString $(stringE key)|]

proxyE :: Type -> Q Exp
proxyE ty = sigE [|Proxy|] [t|Proxy $(pure ty)|]
