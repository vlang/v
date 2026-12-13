module driver

import os
import v.parser
import v.pref
import v.scanner
import v.token

// `v test` builds several test files of one directory into one binary (a batch), and the
// tests of a directory often declare types, functions and constants of the same name
// (`struct Foo`, `fn helper()`, `const text` in many files). Those of a later file of a batch
// get names of their own in the text that the parser reads: `FooVbatchN` and `vbatchN_helper`. The C backend removes
// the marks from what the program prints (FlatGen.set_strip_batch_file_suffixes), so
// `${foo}`, `typeof(foo).name` and `@FN` still show `Foo` and `helper`. A mark joined with
// `_` after the name would make it read as an instance of a generic `Foo` or `helper`.
const batch_type_suffix = 'Vbatch'

const batch_value_prefix = 'vbatch'

const batch_type_keywords = ['struct', 'union', 'enum', 'interface', 'type']

// The compiler gives types of these names a meaning of their own (veb's `Context` and
// `Result`, the ownership marker `Drop`, ...): they keep their names, and clash. Keep in
// sync with test_batch_kept_type_names in cmd/tools/testing/batch.v.
const batch_kept_type_names = ['Array', 'Builder', 'Context', 'Drop', 'Error', 'IError', 'MessageError',
	'Option', 'Result']

// Functions that the program or the test harness calls by their names, and the names that
// `sort(a < b)` and `map(it)` give their values. Keep in sync with
// test_batch_kept_value_names in cmd/tools/testing/batch.v.
const batch_kept_value_names = ['main', 'init', 'cleanup', 'builtin_init', 'testsuite_begin',
	'testsuite_end', 'before_each', 'after_each', 'a', 'b', 'it']

// preload_batch_test_type_renames hands the parser the texts of the test files among
// `files` whose top-level types, functions or globals clash with those of an earlier test
// file, with those renamed. It reports whether it renamed any.
fn preload_batch_test_type_renames(mut p parser.Parser, files []string, backend string, prefs &pref.Preferences) bool {
	mut declared := map[string]bool{}
	mut renamed_any := false
	mut file_number := 0
	for file in files {
		if !is_v3_test_file(file, backend, prefs.target) {
			continue
		}
		file_number++
		source := os.read_file(file) or { continue }
		mut renames := map[string]string{}
		for name in batch_test_declarations(source, prefs) {
			if name in batch_kept_type_names || name in batch_kept_value_names
				|| name.starts_with('test_') {
				continue
			}
			if name in declared {
				renames[name] = if name[0].is_capital() {
					'${name}${batch_type_suffix}${file_number}'
				} else {
					'${batch_value_prefix}${file_number}_${name}'
				}
			} else {
				declared[name] = true
			}
		}
		if renames.len == 0 {
			continue
		}
		p.preload_source(file, batch_test_renamed_source(source, renames, prefs))
		renamed_any = true
	}
	return renamed_any
}

// batch_test_declarations lists the types, functions, globals and constants that `source`
// declares at its top level: `pub struct Foo`, `enum Color`, `type Id = int`, `fn helper()`,
// `__global count int`, `const limit = 3` and the entries of `__global (` and `const (`
// blocks, but not methods, C
// declarations (`struct C.FILE`, `fn C.puts`) nor anything in a string (a program that a
// test compiles).
fn batch_test_declarations(source string, prefs &pref.Preferences) []string {
	tokens := batch_test_tokens(source, prefs)
	mut names := []string{}
	mut depth := 0
	mut i := 0
	for i < tokens.len {
		tok := tokens[i]
		// `@[` opens an attribute that `]` closes.
		if tok.kind in [.lcbr, .lpar, .lsbr, .attribute] {
			depth++
		} else if tok.kind in [.rcbr, .rpar, .rsbr] {
			depth--
		} else if depth == 0 && i + 1 < tokens.len
			&& tok.kind in [.key_fn, .key_struct, .key_union, .key_enum, .key_interface, .key_type,
				.key_global, .key_const] {
			next := tokens[i + 1]
			if tok.kind in [.key_global, .key_const] && next.kind == .lpar {
				// The entries of a `__global (` or `const (` block start their lines, and
				// those of constants are followed by `=`.
				mut j := i + 1
				mut level := 0
				for j < tokens.len {
					kind := tokens[j].kind
					if kind in [.lpar, .lsbr, .lcbr, .attribute] {
						level++
					} else if kind in [.rpar, .rsbr, .rcbr] {
						level--
						if level == 0 {
							break
						}
					} else if level == 1 && kind == .name
						&& batch_test_starts_line(source, tokens[j].pos) && (tok.kind == .key_global
						|| (j + 1 < tokens.len && tokens[j + 1].kind == .assign)) {
						names << tokens[j].lit
					}
					j++
				}
				i = j + 1
				continue
			}
			qualified := i + 2 < tokens.len && tokens[i + 2].kind == .dot
			if next.kind == .name && !qualified
				&& (tok.kind in [.key_fn, .key_global, .key_const] || next.lit[0].is_capital()) {
				names << next.lit
			}
		}
		i++
	}
	return names
}

fn batch_test_tokens(source string, prefs &pref.Preferences) []BatchTestToken {
	mut files := token.FileSet.new()
	file := files.add_file('batch_test.v', source.len)
	mut lex := scanner.new_scanner(prefs, .normal)
	lex.init(file, source)
	mut tokens := []BatchTestToken{cap: source.len / 4}
	for {
		kind := lex.scan()
		if kind == .eof {
			break
		}
		tokens << BatchTestToken{
			kind: kind
			pos:  lex.pos
			lit:  if kind == .name { lex.lit } else { '' }
		}
	}
	return tokens
}

struct BatchTestToken {
	kind token.Token
	pos  int
	lit  string
}

// batch_test_renamed_source returns `source` with the names in `renames` replaced by their
// new names in its code, also in string interpolations, but not in the text of strings or
// comments, nor names of other modules (`mod.Foo`, `C.Foo`). A type is renamed after a dot
// too, as the embedded field of a struct is named like its type. The name of a function or
// global is not, nor where it names a field or a method: a field of a struct or a method
// of an interface at the start of its line, a struct init key or a named argument
// (`helper: 1`), a method in `fn (r R) helper()`, and a define in `$if helper ?`.
fn batch_test_renamed_source(source string, renames map[string]string, prefs &pref.Preferences) string {
	tokens := batch_test_tokens(source, prefs)
	mut modules := ['C', 'JS']
	mut after_import := false
	mut depth := 0
	mut body_depths := []int{}
	mut body_pending := false
	mut method_name_at := -1
	mut condition_end := token.Token.eof
	mut out := []u8{cap: source.len + 64}
	mut copied := 0
	for i, tok in tokens {
		if tok.kind == condition_end {
			condition_end = .eof
		}
		match tok.kind {
			.key_import {
				after_import = true
			}
			.key_struct, .key_union, .key_interface, .key_enum {
				// A declaration (`struct Foo {`, `struct {`), not `$if T is $struct {`.
				previous_kind := if i > 0 { tokens[i - 1].kind } else { token.Token.eof }
				next_kind := if i + 1 < tokens.len { tokens[i + 1].kind } else { token.Token.eof }
				body_pending = previous_kind != .dollar && next_kind in [.name, .lcbr]
			}
			.lcbr {
				depth++
				if body_pending {
					body_depths << depth
					body_pending = false
				}
			}
			.rcbr {
				if body_depths.len > 0 && body_depths.last() == depth {
					body_depths.pop()
				}
				depth--
			}
			.key_if {
				if i > 0 {
					match tokens[i - 1].kind {
						.dollar { condition_end = .lcbr }
						.attribute { condition_end = .rsbr }
						else {}
					}
				}
			}
			.key_fn {
				// `fn (r R) name(`: the name after the receiver is a method's.
				if i + 1 < tokens.len && tokens[i + 1].kind == .lpar {
					mut level := 0
					for j in i + 1 .. tokens.len {
						if tokens[j].kind == .lpar {
							level++
						} else if tokens[j].kind == .rpar {
							level--
							if level == 0 {
								method_name_at = j + 1
								break
							}
						}
					}
				}
			}
			else {}
		}
		if tok.kind == .semicolon && body_pending && depth == 0 {
			// `type Id = int` and other declarations without a body.
			body_pending = false
		}
		if after_import {
			if tok.kind == .name && i > 0 && tokens[i - 1].kind in [.key_import, .dot, .key_as] {
				// `import a.b` names the module `b`, `import a.b as c` names it `c`.
				modules << tok.lit
			} else if tok.kind !in [.key_import, .name, .dot, .key_as] {
				after_import = false
			}
		}
		if tok.kind != .name || tok.lit !in renames {
			continue
		}
		previous := if i > 0 { tokens[i - 1].kind } else { token.Token.eof }
		after_dot := previous == .dot
		if tok.lit[0].is_capital() {
			if after_dot && i > 1 && tokens[i - 2].kind == .name && tokens[i - 2].lit in modules {
				continue
			}
		} else {
			next := if i + 1 < tokens.len { tokens[i + 1].kind } else { token.Token.eof }
			// The same question mark unwraps a runtime option outside a compile-time condition.
			if after_dot || next == .colon || (next == .question && condition_end != .eof)
				|| i == method_name_at {
				continue
			}
			if body_depths.len > 0 && body_depths.last() == depth
				&& (next == .question || batch_test_starts_line(source, tok.pos)) {
				continue
			}
		}
		out << source[copied..tok.pos].bytes()
		out << renames[tok.lit].bytes()
		copied = tok.pos + tok.lit.len
	}
	if copied == 0 {
		return source
	}
	out << source[copied..].bytes()
	return out.bytestr()
}

// batch_test_starts_line reports whether only blanks come before `pos` on its line.
fn batch_test_starts_line(source string, pos int) bool {
	mut i := pos - 1
	for i >= 0 && source[i] != `\n` {
		if source[i] != ` ` && source[i] != `\t` {
			return false
		}
		i--
	}
	return true
}
