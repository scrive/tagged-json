# Revision history for tagged-json

## Unreleased

* `Deriving.TaggedJson.TH` now also gives the derived code as an expression,
  through `mkTaggedParseJSON`, `mkUntaggedParseJSON`, `mkTaggedToJSON`,
  `mkUntaggedToJSON`, `mkTaggedToEncoding`, `mkUntaggedToEncoding`,
  `mkTaggedToPairs`, `mkUntaggedToPairs`, `mkTaggedToSeries`,
  `mkUntaggedToSeries`, `mkTaggedDeclareNamedSchema` and
  `mkUntaggedDeclareNamedSchema`.

  A type can have only one instance of a class, so a hand-written instance
  cannot also derive one. These functions let the instance build on the
  derived code instead of reaching it through a `DerivingVia` newtype.

  ```haskell
  instance FromJSON Duration where
    parseJSON value = do
      duration <- $(mkUntaggedParseJSON durationOptions ''Duration) value
      unless (duration > 0) $ fail "a duration must be positive"
      pure duration
  ```

  They match `genericParseJSON`, `genericToJSON` and the other standalone
  functions that `Deriving.TaggedJson` already exports.

  The schema functions take the type applied to its arguments, because the
  generated code names the field types.

* Added `Deriving.TaggedJson.TH`, a Template Haskell alternative to the
  `DerivingVia` interface.

  ```haskell
  $(deriveTagged [DeriveToJSON, DeriveFromJSON, DeriveToSchema] "tag" myOptions ''MyType)
  $(deriveUntagged [DeriveToJSON, DeriveFromJSON] myOptions ''MyRecord)
  ```

  It produces the same JSON and the same schemas as `Deriving.TaggedJson`. It
  shares the `ToKeyMap` and `SchemaDetails` classes, so you can mix the two
  strategies. It needs no `Generic`, `Generic1` or `HasTaggedOptions` instance,
  and it accepts a type parameter in a positional field.

* Breaking change. `TaggedOptions` no longer takes `String -> String`
  functions. `fieldLabelModifier`, `constructorTagModifier` and
  `datatypeNameModifier` become `fieldLabel`, `constructorTag` and
  `datatypeName`. Each one is a `NameOptions` record: a prefix to remove, a
  suffix to remove, and one `NameStyle` (`AsIs`, `SnakeCase`, `KebabCase`,
  `CamelCase`, `PascalCase`, `LowerCase`, `UpperCase`).

  ```haskell
  -- before
  defaultTaggedOptions
    { fieldLabelModifier = camelTo2 '_' . fromJust . stripPrefix "pt" }

  -- after
  defaultTaggedOptions
    { fieldLabel = defaultNameOptions {prefix = "pt", style = SnakeCase} }
  ```

  An affix that is not present now leaves the name unchanged. The old
  `fromJust . stripPrefix` idiom threw an error at run time.

* Breaking change. `tagDescription` is no longer a field of `TaggedOptions`.
  `schemaTagDescription` always overwrote it before any code read it, so
  setting it did nothing.

## 0.1.0.0 -- YYYY-mm-dd

* First version. Released on an unsuspecting world.
