# Revision history for tagged-json

## 1.0.0.0 -- 2026-12-03

* Schemas of tagged sum types declare their tag field as the `discriminator` of their `oneOf`.
* A record field whose schema name is already declared with a different schema now fails with an
  error, instead of silently referencing the schema declared first.

## 0.1.0.0 -- 2026-03-30

* First version.
