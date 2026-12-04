# Revision history for tagged-json

## 1.0.0.0 -- 2026-12-03

* Introduce support for Redoc 3, drop support for Redoc 2.
* Schemas of tagged sum types declare their tag field as the `discriminator` of their `oneOf`.
* Discriminated unions' variants are now named schemas, instead of inline schemas.
* Declaring two different identically named schemas is now an error.
* A schema's own `properties` are no longer copied into the branches of its `oneOf`, so a schema can
  have both `properties` and `oneOf`. Redoc 3 renders the schema's own properties before those of
  the selected branch.
* OpenAPI specs can't be generated for constructors with two anonymous sum types, for example
  `data T = MkT SumA SumB`. Previously the first argument's `oneOf` was silently left out of the
  schema.

## 0.1.0.0 -- 2026-03-30

* First version.
