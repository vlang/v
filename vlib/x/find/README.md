# x.find

`x.find` is a small, self-contained module for shared ignore-aware directory
traversal and bounded complete-record output streaming. It gives find-like and
grep-like tools the same `IgnoreRules`, the same `Options`, and the same
`ChunkWriter` without buffering an entire result set in memory.

The design follows Kujo's Find and grep idea of sharing ignore traversal and
emitting bounded complete-record output chunks while other work continues.
V's `os.walk_dir` already uses `O_NOFOLLOW` directory descriptors on Linux and
confined directory opens on Windows, but its callback cannot carry caller
state or propagate errors. `find.walk` complements it with an `os.ls` /
`os.lstat` traversal that propagates visitor errors, applies ignore rules
before reading ignored directories, and confines symlink descent to `root`.

## Ignore rules

`parse_ignore(data string) IgnoreRules` parses `.gitignore`-style lines:

- blank lines and `#` comments are skipped; `\#` and `\!` escape the prefix
- `!pattern` negates a rule; the last matching rule wins
- a trailing `/` restricts the rule to directories
- a leading `/` anchors the rule to the search root; patterns containing a `/`
  in the middle are also anchored, as in gitignore
- `*` and `?` match within one path component, `**/` matches zero or more
  whole directories, and `[abc]`, `[a-z]`, `[!a-z]` match character classes
- `**` before other text, as in `logs/**.log`, or after a wildcard in the same
  component, as in `a/?**/b`, means the same as `*` and does not cross `/`

`load_ignore_file(path string) !IgnoreRules` reads a file and parses it.
`ignored(path string, is_dir bool) bool` takes a `/`-separated path relative to
the search root. Set `IgnoreRules.ignore_git = true` to ignore every directory
named `.git` as if a `.git/` rule came first; explicit rules can negate it.
Patterns without a separator may match at any component boundary. Negation
cannot re-include files inside a directory that was already skipped, matching
gitignore's directory-skipping behavior.

## Walking

`Options` has `@[params]` fields: `max_depth int` (0 = unlimited; children of
`root` are at depth 1), `include_dirs bool`, `follow_symlinks bool` (default
false), `extensions []string`, and `rules ?&IgnoreRules` (set with
`rules: &my_rules`).

`Entry` has `path string`, `is_dir bool`, and `size i64`. `path` is relative to
`root` with `/` separators; the root itself is not emitted, and directories
report size 0. `walk(root string, opts Options, visit fn (Entry) !) !` visits
entries in deterministic lexical order (depth-first, pre-order) and propagates
visitor errors immediately. Directories filtered by `extensions` are still
traversed; the extension filter applies to files only.

Symlinks inside `root` are reported as non-directory entries and never
descended into by default. When `follow_symlinks: true`, descent resolves the
target with `os.stat` but stays confined to `os.real_path(root)` and skips
targets already visited, so links pointing outside `root` and symlink cycles
are not followed. `root` itself is opened as the starting directory chosen by
the caller. This is a runtime symlink guard (`os.is_link` on Windows catches
junctions too), not an `O_NOFOLLOW` descriptor walk; use `os.walk_dir` for
adversarial filesystems where descriptor-level confinement is required.

## Bounded chunks

`ChunkWriter` buffers complete records and flushes them to an `io.Writer` in
chunks of at most `max_bytes` bytes. `write_record(record string) !` flushes
the pending records before appending a record that would exceed the limit, so
no record is ever split across writes. Oversized records (`record.len >
max_bytes`) and non-positive limits return clear errors and leave the writer
usable. Call `flush() !` once the producer is done. A short or failed write can leave
a partial record in the sink. The writer then rejects further writes and flushes
to prevent silent data loss or duplicate output.

## Example

```v
module main

import io
import os
import x.find

fn main() {
	mut rules := find.parse_ignore('*.log\n!important.log\nbuild/\n')
	rules.ignore_git = true
	opts := find.Options{
		extensions: ['.v', '.log']
		rules:      &rules
	}

	mut out := os.stdout()
	mut w := io.Writer(&out)
	mut writer := find.new_chunk_writer(mut w, 4096)
	writer_ref := &writer
	find.walk('.', opts, fn [writer_ref] (e find.Entry) ! {
		return writer_ref.write_record('${e.path}\n')
	}) or { panic(err) }
	writer.flush() or { panic(err) }
}
```

## Scope

This module is stdlib-only and uses no `unsafe` code. It does not implement
full gitignore semantics (escaped whitespace inside patterns, `.gitignore`
file discovery per directory, or negative patterns inside ignored
directories), nor does it spawn worker threads; callers can compose it with
V's concurrency primitives and share one `&IgnoreRules` across concurrent
find-like and grep-like traversals.
