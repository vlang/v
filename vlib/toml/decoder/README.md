## Description

`toml.decoder` finishes parsed TOML values. A `Decoder{scanner}` with
`decode(mut value)` resolves quoted-string escapes and converts the raw AST
nodes into their final values. The parser uses it when `decode_values` is
enabled, so user code normally does not call it directly.
