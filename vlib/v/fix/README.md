# v.fix

`v.fix` is the AST-based modernization framework behind `v fix`. It follows the
model of Go's revamped `go fix`: vet-style analyzers inspect a parsed file and
propose small text edits anchored at AST positions, rather than running a
formatter over the whole file.

## Public API

```v
import v.flat

pub struct Fix {
pub:
	path    string
	line    int
	message string
}

pub struct Edit {
pub:
	start       int
	end         int
	replacement string
	message     string
}

pub interface Fixer {
	name() string
	edits(a &flat.FlatAst, source string) []Edit
}
```

`Registry` holds the active `Fixer` values. `default_registry()` returns the
bundled fixers, and `Registry.with(fixer)` returns a copy with an extra fixer.

- `apply(source string, path string) !string` returns the rewritten source.
- `fixes(source string, path string) ![]Fix` returns the proposed diagnostics.
- `apply_file(path string, write bool) ![]Fix` reads a file, returns its fixes,
  and writes it back only when `write` is true and changes exist.

The `Registry` type offers the same `apply`, `fixes`, and `apply_file` methods
for a custom set of fixers.

## Edit safety

All proposed edits are validated against the source length, sorted by start
offset, and de-overlapped before application. When two fixers (or nested AST
nodes) propose overlapping ranges, the first edit in deterministic order wins
and the other is discarded. Edits are applied in one forward pass, so bytes
outside the edited ranges are copied verbatim, including line endings and
comments.

## Bundled fixers

- `waitgroup_go`: rewrites `wg.add(1)` followed immediately by
  `go`/`spawn fn [mut wg] () { ...; wg.done() }()` to
  `wg.go(fn [mut wg] () { ... })`. It requires a simple dotted identifier
  receiver, an `add(1)` literal, a zero-parameter closure (captures are kept),
  exactly one `<recv>.done()` as its final statement, and no `return`, `defer`,
  `goto`, `add`, or extra `done` call inside. Comments between the two statements
  or inside the call arguments prevent the rewrite.
- `bool_compare`: removes redundant `== true` / `== false` comparisons in `if`
  conditions; `== false` becomes `!expr`, parenthesized when `expr` is compound.
  Conditions containing comments are left alone.

## Command

```shell
v fix [-w] <file-or-dir> [...]
```

Without `-w`, `v fix` prints `path:line: message` for each proposed change and
exits 0. With `-w`, files with changes are rewritten in place. Missing paths or
unreadable files produce an error on stderr and exit code 1. Directory walks
skip `.git`, `node_modules`, and `testdata`.
