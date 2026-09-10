# Revision history for tagged-json

## Unreleased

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
