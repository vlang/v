// Module `fix` applies safe, AST-driven modernizations to V source files.
//
// Like Go's vet-analyzer-backed `go fix`, each fixer inspects a parsed file and
// proposes small text edits anchored at AST node positions. Edits are sorted and
// de-overlapped before they are applied, so unrelated code is never reformatted.
module fix

import os
import v.flat
import v.parser
import v.pref

// Fix describes one modernization found in a file.
pub struct Fix {
pub:
	path    string
	line    int
	message string
}

// Edit is a half-open byte range `[start, end)` of a source file, replaced by
// `replacement`. `message` explains the rewrite for diagnostics.
pub struct Edit {
pub:
	start       int
	end         int
	replacement string
	message     string
}

// Fixer is a vet-style AST analyzer that proposes source edits for one file.
// Implementations must only propose edits inside `source` and should avoid
// overlapping edits with other fixers; the registry enforces non-overlap.
pub interface Fixer {
	name() string
	edits(a &flat.FlatAst, source string) []Edit
}

// Registry holds the set of fixers used for one run.
pub struct Registry {
pub:
	fixers []Fixer
}

// default_registry returns a registry containing every bundled fixer.
pub fn default_registry() Registry {
	return Registry{
		fixers: default_fixers()
	}
}

// default_fixers returns the bundled fixers in deterministic order.
pub fn default_fixers() []Fixer {
	mut fixers := []Fixer{}
	fixers << WaitgroupGoFixer{}
	fixers << BoolCompareFixer{}
	return fixers
}

// with returns a copy of the registry with `fixer` appended.
pub fn (r Registry) with(fixer Fixer) Registry {
	mut fixers := r.fixers.clone()
	fixers << fixer
	return Registry{ fixers: fixers }
}

// collect parses `source` and returns the non-overlapping edits all fixers propose.
pub fn (r Registry) collect(source string, path string) ![]Edit {
	a := parse_source(path, source)
	mut proposed := []Edit{}
	for fixer in r.fixers {
		name := fixer.name()
		for edit in fixer.edits(a, source) {
			proposed << Edit{
				start:       edit.start
				end:         edit.end
				replacement: edit.replacement
				message:     if edit.message == '' { name } else { '${name}: ${edit.message}' }
			}
		}
	}
	return merge_edits(proposed, source)
}

// fixes returns the diagnostics for all edits that would be applied to `source`.
pub fn (r Registry) fixes(source string, path string) ![]Fix {
	edits := r.collect(source, path)!
	mut out := []Fix{cap: edits.len}
	for edit in edits {
		out << Fix{
			path:    path
			line:    line_of(source, edit.start)
			message: edit.message
		}
	}
	return out
}

// apply returns `source` with all non-overlapping fixes applied.
pub fn (r Registry) apply(source string, path string) !string {
	return apply_edits(source, r.collect(source, path)!)
}

// apply_file reads `path`, applies the registry's fixers, and writes the file
// back only when `write` is true and at least one fix was found. It returns the
// fixes that were (or would be) applied.
pub fn (r Registry) apply_file(path string, write bool) ![]Fix {
	source := os.read_file(path)!
	edits := r.collect(source, path)!
	mut out := []Fix{cap: edits.len}
	for edit in edits {
		out << Fix{
			path:    path
			line:    line_of(source, edit.start)
			message: edit.message
		}
	}
	if write && out.len > 0 {
		os.write_file(path, apply_edits(source, edits))!
	}
	return out
}

// apply_file reads `path` and applies the bundled fixers, writing in place when
// `write` is true, and returns the fixes found.
pub fn apply_file(path string, write bool) ![]Fix {
	return default_registry().apply_file(path, write)!
}

// fixes returns the fixes the bundled fixers would apply to `source`.
pub fn fixes(source string, path string) ![]Fix {
	return default_registry().fixes(source, path)!
}

// apply returns `source` rewritten by the bundled fixers.
pub fn apply(source string, path string) !string {
	return default_registry().apply(source, path)!
}

// parse_source parses one source text with formatter settings so that `$if`
// branches for every platform keep their positions in the text.
fn parse_source(path string, source string) &flat.FlatAst {
	mut prefs := pref.new_preferences()
	prefs.is_fmt = true
	prefs.preserve_comptime_conditionals = true
	mut p := parser.Parser.new(prefs)
	p.preload_source(path, source)
	return p.parse_file(path)
}

// merge_edits discards out-of-range edits and overlapping edits, returning a
// list sorted by start offset. The first fixer to propose a range wins.
fn merge_edits(proposed []Edit, source string) []Edit {
	mut remaining := proposed.filter(it.start >= 0 && it.end >= it.start && it.end <= source.len)
	mut out := []Edit{cap: remaining.len}
	mut last_end := 0
	for remaining.len > 0 {
		// Pick the earliest start, preserving proposal order for equal starts.
		mut best := 0
		for i in 1 .. remaining.len {
			if remaining[i].start < remaining[best].start {
				best = i
			}
		}
		edit := remaining[best]
		remaining.delete(best)
		if edit.start < last_end {
			continue
		}
		out << edit
		last_end = edit.end
	}
	return out
}

// apply_edits applies sorted, non-overlapping edits with a single forward pass.
pub fn apply_edits(source string, edits []Edit) string {
	mut out := ''
	mut cursor := 0
	for edit in edits {
		out += source[cursor..edit.start]
		out += edit.replacement
		cursor = edit.end
	}
	out += source[cursor..]
	return out
}

// line_of returns the 1-based line number of `offset` in `source`.
fn line_of(source string, offset int) int {
	if offset <= 0 {
		return 1
	}
	end := if offset > source.len { source.len } else { offset }
	return 1 + source[..end].count('\n')
}

// expr_of unwraps an expression statement and returns its expression node id.
fn expr_of(a &flat.FlatAst, stmt_id flat.NodeId) flat.NodeId {
	n := a.node(stmt_id)
	if n.kind == .expr_stmt && n.children_count == 1 {
		return a.child(n, 0)
	}
	return flat.empty_node
}
