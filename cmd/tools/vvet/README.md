# V vet

`v vet file.v` checks formatting and documentation of public functions.
`v vet directory/` applies the same checks to each V source file in the directory,
including subdirectories, and reports their collected diagnostics. Below the directory
you specify, it skips directories named exactly `test`, `slow_test`, or `testdata`.
It still checks files such as `foo_test.v` and directories such as `contest`.
To check a `testdata` directory directly, run `v vet path/to/testdata`.

Documentation comments must immediately precede the function or its attributes.
File headers and comments separated by blank lines do not document a function.
Only parsed declarations are checked. Function examples inside strings or block comments
do not need documentation.

On a line of its own, `// vfmt off` suspends whitespace checks until `// vfmt on` or the
end of the file. Both directives can be indented.

For strings, vet suggests `s == ''` for `s.len <= 0`. It leaves arithmetic expressions
and comparisons such as `s.len >= 0` alone.

Use `-F` for function-size notices, `-r` for repeated-expression notices, and `-I`
for possible inlining notices. The inlining check recognizes `inline` in grouped and
stacked attributes. These options follow `vet`:

```sh
v vet -F -r -I directory/
```

Use `-u` (or `-unsafe`) to report `unsafe` blocks that do not need `unsafe`: each
block is unwrapped and the file is checked again with the compiler, and it is
reported only when the check adds no diagnostic. `-u -fix` removes the reported
blocks, reformats the file, and keeps the result only if it still checks.

```sh
v vet -u -fix directory/
```

A library file can use declarations of its sibling files, which checking it
alone does not see. Add `-module` to check it in the context of its whole
module. The compiler checks a temporary copy of the module's V sources.
The original files stay in place. Expressions that could change precedence
when unwrapped keep their blocks.

Repeated-expression and inlining notices use occurrence thresholds. Configure them
with `VET_CALLEXPR_CUTOFF`, `VET_INFIXEXPR_CUTOFF`, or `VET_FNS_CALL_CUTOFF` when
checking smaller examples.
