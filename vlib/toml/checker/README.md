## Description

`toml.checker` validates parsed TOML values against the specification.
`Checker{scanner}` provides `check(value)`, `check_quoted(quoted)` and
`check_comment(comment)`, which verify structure, string escapes and comment
characters. `allowed_basic_escape_chars` lists the escapes permitted in basic
strings.

It is used by the TOML parser and is not normally called by user code.
