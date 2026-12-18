# tagged-json

`tagged-json` helps you derive `aeson` and `openapi3` instances with a flat,
explicitly tagged JSON representation.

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
- The OpenAPI schema of a sum type is a `oneOf` with a `discriminator` on the tag field. Each
  constructor's schema is declared separately, named `<type schema name>.<tag value>`. Characters
  in the tag value other than ASCII letters, digits and `._-` become `_`; two tags of one type that
  give the same name are an error.
- Don't use `toSchema` on a sum type, or on a type that contains one: it drops the declared
  constructor schemas, so the `$ref`s in its result point to components that don't exist. This is
  how `toSchema` works in openapi3 for any named type a schema refers to. Use `declareSchemaRef`,
  or `declareSchema` to change the schema before using it, for example in a hand-written instance:

  ```haskell
  instance ToSchema Wrapper where
    declareNamedSchema _ = do
      schema <- declareSchema (Proxy @SumType)
      pure $ NamedSchema (Just "wrapper") (schema & #description ?~ "A wrapped sum")
  ```
- openapi3's `validateToJSON`, and so servant-openapi3's `validateEveryToJSON`, reject valid JSON
  of a sum constructor whose argument is another sum, and of a constructor with a sum next to other
  positional arguments. Their schema has both `properties` and a `oneOf`, and openapi3's validator
  checks only the `oneOf` branches, which don't list the other properties. The schema itself is
  valid: in JSON Schema, a schema's `properties` and its `oneOf` both apply.
- Be aware that the auto-generated OpenAPI schema names may cause conflicts. Use `schemaName` to
  disambiguate if necessary.
