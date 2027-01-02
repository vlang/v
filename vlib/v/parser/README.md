# Parsing

A module declaration must precede imports and other statements. A script may start with a shebang.

Main-module functions cannot be named `dump`, `sizeof`, `typeof`, or `isreftype`.
These names have builtin syntax, so the compiler reports a redefinition error at the function
declaration. Methods, C declarations, and qualified functions in other modules can use these names.

Multiple assignment rejects extra values on the right of `:=` or `=`.
A single function call may return values for several variables.

In V function definitions, `struct` cannot name a parameter, even in a grouped list.

An anonymous struct return type consumes its own braces. A V function definition still needs
a separate body. Both `is` and `!is` require a type on the right.

Separate each map key from its value with `:`. A map spread such as `...other` needs no colon.
When every entry is a single expression on its own line, the braces may be another construct in the
wrong place, so the checker reports them. In a generic function or method and in a `$for` body the
parser still reports them at once, because the checker does not see their entries there.

Specify a key type between the brackets of a map type, as in `map[string]int`.

A constant needs a value or a declared type. A bare `const aa` is a parse error.

A stray `)` at the start of a statement is a parse error.
Where an expression is required, a stray `=`, `:=`, `:`, `==`, `]` or `)` is reported at that token.
A cast and `dump` accept a comma after their value, as in `u8(1,)`.

Parenthesized expressions may span lines, including a line break before the closing `)`.
Line comments in a multiline condition preserve its grouping and any following `&&` or `||`.

Close a `sizeof` argument before the array size ends, as in `[64 - sizeof(u64)]u8`.

Fixed array field types require a closing `]` after the size, as in `[n]int`.

The parser reports a missing `)` when a struct ends inside a parenthesized field type.

A struct initializer may put its opening `{` on the next line after the type name,
including qualified names and generic types. An explicit `;` still ends the preceding statement.

A field type cannot end with an arithmetic operator. Write a default value after `=`,
as in `count int = 1 + 2`.

A mutable struct section starts with `mut:` or `pub mut:`. The parser rejects `mut mut:`.

`Parser.preload_source(path, source)` supplies a source snapshot for subsequent parsing and
sibling declaration scans. `clear_preloaded_sources()` restores disk reads for those paths.
Parallel prepasses and full parses use the same preloaded text, including empty sources.
Set `Parser.keep_source_texts` to keep parsed text in `FlatAst.source_texts`, keyed by file ID,
after parser buffers are released. The checker can index import lines from these snapshots.
`release_source_storage()` preserves these snapshots while dropping temporary parsing buffers.
After the last consumer of the parser and its AST has finished, call `release_source_texts()`
to release retained C-owned file buffers and clear the snapshots. Borrowed preloaded sources
remain owned by the caller. The compiler driver performs this final cleanup on normal returns
and on diagnostic exits.
The compiler driver preloads module-validation reads only when the module cache is disabled;
cache-enabled builds retain disk reads so parsing and cache signatures use the existing flow.

A number cannot name an interface member. Array lengths in method signatures can be numeric.

A fixed array literal takes a single trailing `!`, as in `[1, 2]!`.

Enum fields require names. To give a field a numeric value, write `one = 1`.

Bare builtin compile-time flags, such as `$if windows`, retain their compile-time meaning
even when a local variable has the same name. This applies to `$if` statements and expressions.

A `$if` expression needs a selected branch. Use `$else` to supply a fallback value.

A `$match` expression also needs a selected branch with a value. Use `$else` to supply a fallback.

A struct field can escape a keyword with `@`, as in `@type int`. A bare `@` is invalid.

Map values cannot start with `)` or `]`. A comparison operator such as `==` cannot start a
`match` pattern. Use a complete comparison in a `match true` branch.
