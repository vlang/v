## Description

`toml.scanner` turns TOML text into tokens. `new_scanner(config)`,
`new_simple(config)`, `new_simple_file(path)` and `new_simple_text(text)` create
a `Scanner`, and `scan()` returns the next `token.Token` (release the scanner
with `free()`).

`Config{input, tokenize_formatting}` selects the source and whether
whitespace, tab, carriage return and newline tokens are produced.

Within array values, newlines keep the scanner in value mode so that decimals and
special floats such as `nan` and `inf` remain number tokens. After the array closes,
the next line can start with a dotted numeric key.
