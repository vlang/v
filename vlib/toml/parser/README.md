## Description

`toml.parser` builds the TOML document tree from a token stream.
`new_parser(Config{scanner, run_checks, decode_values})` creates a `Parser`,
which reads tokens from a `toml.scanner.Scanner`, validates the document
(`run_checks`), decodes values (`decode_values`) and reports syntax errors.
`DottedKey` represents a key path such as `a.b.c`.

Bare keys can contain letters, digits, underscores and hyphens in any order.
The names `true` and `false` are valid keys in inline tables and arrays of tables.

Arrays and inline tables reject leading and repeated commas. In arrays, comments and
line breaks may appear on either side of a comma. A comma is required between values
and optional after the final value.

The public entry points are in the `toml` module (`toml.parse_text` and
`toml.parse_file`); this submodule is their implementation.
