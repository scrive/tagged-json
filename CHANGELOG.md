# Revision history for tagged-json

## 1.0.0.0 -- 2026-12-03

* Introduce support for Redoc 3, drop support for Redoc 2.
* Schemas of tagged sum types declare their tag field as the `discriminator` of their `oneOf`.
* Discriminated unions' variants are now named schemas, instead of inline schemas.
  A variant's schema is named `<type>.<tag>`, where characters other than ASCII letters, digits and
  `._-` in the tag become `_`. Two tags of one type that give the same name are an error, and so is
  a branch that `schemaCustomize` left without a tag.
* Declaring two different identically named schemas is now an error.
* A schema's own `properties` are no longer copied into the branches of its `oneOf`, so a schema can
  have both `properties` and `oneOf`. Redoc 3 renders the schema's own properties before those of
  the selected branch. openapi3's `validateToJSON` checks only the `oneOf` branches, so it now
  rejects values of nested sums and of sums next to other positional arguments, although they
  match the schema.
* OpenAPI specs can't be generated for constructors with two anonymous sum types, for example
  `data T = MkT SumA SumB`. Previously the first argument's `oneOf` was silently left out of the
  schema. The same applies to two positional arguments that both have `items`, or different
  `additionalProperties`.
* Positional arguments' `allOf`, `anyOf` and `not` are all kept: previously only the last
  argument's were. Their examples are merged when all of them have an object example, and dropped
  otherwise.
* A constructor schema's example includes the tag, so it matches the schema.

## 0.1.0.0 -- 2026-03-30

* First version.
