# Compile-time error messages

`$compile_error` accepts a plain string literal as its message.
Concatenated strings, interpolation, and other expressions receive an explicit parser diagnostic.
In generic reflection loops, selected errors include the directive's source location and are
reported once, without treating the directive as an ordinary function call.
With `-json-errors`, the diagnostic keeps its structured file, line, column, and message fields.

## Unknown symbols in a single file

When the checker reports an unknown unqualified name in a single `.v` file, V suggests
compiling its folder so the compiler can see sibling files. For example, use `v .` when
`main.v` calls a function defined in `banner.v` in the same directory.

Missing fields and qualified names do not trigger this suggestion.
The suggestion counts toward `-message-limit`. Both `-n` and `-json-errors` suppress it.

## String literal diagnostics

A three-digit octal escape in a string or rune literal must fit in one byte.
The largest valid escape is `\377`. Values from `\400` through `\777` are rejected.

The `#` flag in an interpolation format such as `${255:#x}` is unsupported.
The compiler points to `#`. To include a hexadecimal prefix, write `0x${255:x}`.
