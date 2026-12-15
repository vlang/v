# Compile-time error messages

`$compile_error` accepts a plain string literal as its message.
Concatenated strings, interpolation, and other expressions receive an explicit parser diagnostic.
In generic reflection loops, selected errors include the directive's source location and are
reported once, without treating the directive as an ordinary function call.
With `-json-errors`, the diagnostic keeps its structured file, line, column, and message fields.

## Unknown symbols in a single file

When a checker error reports an unknown symbol while compiling one `.v` file, V suggests
compiling its folder so the compiler can see sibling files. For example, use `v .` when
`main.v` calls a function defined in `banner.v` in the same directory.

The suggestion counts toward `-message-limit`. Both `-n` and `-json-errors` suppress it.
