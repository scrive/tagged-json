# tagged-json

`tagged-json` helps you derive `aeson` and `openapi3` instances with a flat,
explicitly-tagged JSON representation.

It offers two interchangeable ways to derive those instances:

- `Deriving.TaggedJson` - `DerivingVia`, using the `GTagged`/`GUntagged` newtypes
- `Deriving.TaggedJson.TH` - Template Haskell splices

Both produce the same JSON and the same OpenApi schemas, and rely on the same
`ToKeyMap`/`SchemaDetails` classes, so types derived either way can be nested
inside each other.

## What it provides

- Deriving via `GTaggedJSON` for:
  - `ToJSON`
  - `FromJSON`
  - `ToSchema`
  - `ToKeyMap` (helper class used by the generic JSON encoder)
- Flat object encoding (no extra wrapper nesting for constructors/newtypes)
- Explicit sum tags (`tagKey`) for unambiguous sum decoding
- Configurable field/constructor/datatype naming, via a closed set of
  `NameStyle`s plus a prefix/suffix to strip (`NameOptions`)
- Optional omission of `Nothing` fields during encoding
- Schema customization via `SchemaDetails`

## Development

To run the tests, run:

```bash
cabal test
```

To compare the two derivation strategies on the same types, run:

```bash
cabal bench
```

The benchmark stops before it measures anything if the two strategies disagree
on the JSON or on the schema.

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
- [example/DerivingVia.hs](example/DerivingVia.hs) - `DerivingVia`
- [example/TemplateHaskell.hs](example/TemplateHaskell.hs) - Template Haskell
- [example/GenericInstances.hs](example/GenericInstances.hs) - hand-written instances

All three derive the same types and print the same JSON.

Run the example with:

```bash
cabal run tagged-json-example
```

## Notes

- If a datatype has multiple constructors, `tagKey` must be set.
- Template Haskell interprets the `TaggedOptions` at compile time, so every JSON
  key and tag value becomes a string literal in the generated code. The options
  value has to come from another module, or from a declaration group above the
  splice.
- If two types with the same name co-exist in the same OpenApi schema, their definitions will conflict.
