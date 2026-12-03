# Revision history for tagged-json

## 1.0.0.0 -- 2026-12-03

* Schemas of tagged sum types declare their tag field as the `discriminator` of their `oneOf`.
* Each constructor of a tagged sum type is declared as a schema of its own, named
  `<type schema name>_<tag value>`, and referenced from the `oneOf` and the discriminator's `mapping`.
* A schema's own `properties` are no longer copied into the branches of its `oneOf`, so a schema can
  have both. Redoc 3 renders the schema's own properties before those of the selected branch.
* Declaring a schema for a record field or a sum type constructor whose name is already declared with
  a different schema now fails with an error, instead of silently referencing the schema declared first.

## 0.1.0.0 -- 2026-03-30

* First version.
