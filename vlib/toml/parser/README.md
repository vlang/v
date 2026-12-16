## Description

`toml.parser` builds the TOML document tree from a token stream.
`new_parser(Config{scanner, run_checks, decode_values})` creates a `Parser`,
which reads tokens from a `toml.scanner.Scanner`, validates the document
(`run_checks`), decodes values (`decode_values`) and reports syntax errors.
`DottedKey` represents a key path such as `a.b.c`.

The public entry points are in the `toml` module (`toml.parse_text` and
`toml.parse_file`); this submodule is their implementation.
