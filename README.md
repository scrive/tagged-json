# tagged-json

`tagged-json` helps you derive `aeson` and `openapi3` instances with a flat,
explicitly-tagged JSON representation.

It is built around `DerivingVia` and one exported module: `Deriving.TaggedJson`.

## What it provides

- Deriving via `GTaggedJSON` for:
  - `ToJSON`
  - `FromJSON`
  - `ToSchema`
  - `ToKeyMap` (helper class used by the generic JSON encoder)
- Flat object encoding (no extra wrapper nesting for constructors/newtypes)
- Explicit sum tags (`tagKey`) for unambiguous sum decoding
- Configurable field/constructor/datatype name modifiers
- Optional omission of `Nothing` fields during encoding
- Schema customization via `SchemaDetails`

## Development

To run the tests, run:

```bash
cabal test
```

Formatting:

```bash
fourmolu -i .
cabal-fmt -i tagged-json.cabal
```

Linting:

```bash
hlint -j .
```

## Usage example

See the runnable example in:

- [example/Main.hs](example/Main.hs)
- [example/DerivingVia.hs](example/DerivingVia.hs)

Run the example with:

```bash
cabal run tagged-json-example
```

## Notes

- If a datatype has multiple constructors, `tagKey` must be set.
- The schema of a sum type is a `oneOf` with a `discriminator` on the tag field. Each constructor's
  schema is declared separately, named `<type schema name>_<tag value>`, and referenced from the
  `oneOf` and the discriminator's `mapping`.
- Schema names come from the datatype names, so two types with the same name (or two instantiations of
  a parameterised type) get the same schema name. When a field of a derived type, or a constructor of a
  derived sum type, needs a schema name that is already declared with a different schema, declaring the
  schema fails with an error. Set `schemaName` to make the names unique. Clashes between schemas that
  tagged-json doesn't declare itself are not detected.
- The schemas of a constructor's positional arguments are merged into one schema, which can hold only
  one `oneOf`. If two positional arguments have a schema with a `oneOf` (for example, two sum types),
  declaring the schema fails with an error. Use a record constructor instead.
