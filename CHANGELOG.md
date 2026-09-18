# Revision history for tagged-json

## Unreleased

* Added `Deriving.TaggedJson.TH`, a Template Haskell alternative to the
  `DerivingVia` interface:

  ```haskell
  $(deriveTagged [DeriveToJSON, DeriveFromJSON, DeriveToSchema] "tag" myOptions ''MyType)
  $(deriveUntagged [DeriveToJSON, DeriveFromJSON] myOptions ''MyRecord)
  ```

  It produces the same JSON and schemas as `Deriving.TaggedJson` - the test
  suite asserts both against one set of golden strings - and shares the
  `ToKeyMap` and `SchemaDetails` classes, so the two strategies can be mixed.

  Compared with the `DerivingVia` interface it needs no `Generic`/`Generic1`
  instance, no `HasTaggedOptions` instance, and reports mistakes at the splice
  with a readable message instead of a missing-instance error. It also lifts the
  restriction that a type parameter must sit behind a named field, and supports
  types with more than one parameter.

* `tagDescription` is no longer a field of `TaggedOptions`. It was always
  overwritten by `schemaTagDescription` before being read, so setting it had no
  effect; it is now threaded internally.

* **Breaking**: `TaggedOptions` no longer takes arbitrary `String -> String`
  functions.  The `fieldLabelModifier`, `constructorTagModifier` and
  `datatypeNameModifier` fields are replaced by `fieldLabel`, `constructorTag`
  and `datatypeName`, each a `NameOptions` record selecting a prefix to strip,
  a suffix to strip, and one `NameStyle` (`AsIs`, `SnakeCase`, `KebabCase`,
  `CamelCase`, `PascalCase`, `LowerCase`, `UpperCase`).

  Migration is mechanical:

  ```haskell
  -- before
  defaultTaggedOptions
    { fieldLabelModifier = camelTo2 '_' . fromJust . stripPrefix "pt" }

  -- after
  defaultTaggedOptions
    { fieldLabel = defaultNameOptions {prefix = "pt", style = SnakeCase} }
  ```

  Affix stripping is now total: a prefix or suffix that is not present leaves
  the name unchanged, where the `fromJust . stripPrefix` idiom used to throw at
  runtime.

## 0.1.0.0 -- YYYY-mm-dd

* First version. Released on an unsuspecting world.
