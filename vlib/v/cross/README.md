# Target triples

Use `cross.parse_triple` to split `arch[-vendor]-os[-env]` into its components.
The parser trims surrounding whitespace, lowercases the input and rejects empty or extra
components. For example, `aarch64-unknown-linux-musl` has vendor `unknown` and environment
`musl`. Its `canonical()` spelling is `arm64-linux-musl`.

A well-formed triple can name an unsupported target. Use `cross.is_supported_triple` or
`Triple.is_supported()` to check support. Use `cross.target_from_triple` or `Triple.target()`
to get a `pref.Target` or an error with a toolchain hint. These functions do not check for
installed compilers.
