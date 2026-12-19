## Description

`toml.ast` is the abstract syntax tree produced by the TOML parser.

- `Value` is a sum type over the scalar nodes (`Bool`, `Number`, `Quoted`,
  `Date`, `Time`, `DateTime`, `Null`), arrays (`[]Value`) and tables
  (`map[string]Value`).
- `Key` is a sum type over `Bare`, `Bool`, `Null`, `Number` and `Quoted`.
- `DateTimeType` groups `Date`, `DateTime` and `Time`.
- Every node keeps its source position (`token.Pos`) and has a `str()`
  rendering.

The nodes are created by `toml.parser` and consumed by `toml.decoder`; user
code normally works with the decoded document instead.
