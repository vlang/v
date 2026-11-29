module driver

import os
import v.parser
import v.pref
import v.scanner
import v.token

// `v test` builds several test files of one directory into one binary (a batch), and the
// tests of a directory often declare types of the same name (`struct Foo` in many files).
// The type of a later file of a batch gets a name of its own, `FooVbatchN`, in the text
// that the parser reads; the C backend removes the suffix from what the program prints
// (FlatGen.set_strip_batch_file_suffixes), so `${foo}` and `typeof(foo).name` still show
// `Foo`. The suffix has no `_`: `Foo_...` would be read as an instance of a generic `Foo`.
const batch_type_suffix = 'Vbatch'

const batch_type_keywords = ['struct', 'union', 'enum', 'interface', 'type']

// The compiler gives types of these names a meaning of their own (veb's `Context` and
// `Result`, the ownership marker `Drop`, ...): they keep their names, and clash. Keep in
// sync with test_batch_kept_type_names in cmd/tools/testing/batch.v.
const batch_kept_type_names = ['Array', 'Builder', 'Context', 'Drop', 'Error', 'IError', 'MessageError',
	'Option', 'Result']

// preload_batch_test_type_renames hands the parser the texts of the test files among
// `files` whose type declarations clash with those of an earlier test file, with those types
// renamed. It reports whether it renamed any.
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
		names := batch_test_type_declarations(source)
		mut renames := map[string]string{}
		for name in names {
			if name in batch_kept_type_names {
				continue
			}
			if name in declared {
				renames[name] = '${name}${batch_type_suffix}${file_number}'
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

// batch_test_type_declarations lists the types that `source` declares at its top level, at
// the start of a line, as `v fmt` writes them: `pub struct Foo`, `enum Color`, `type Id = int`.
fn batch_test_type_declarations(source string) []string {
	mut names := []string{}
	for raw_line in source.split_into_lines() {
		mut line := raw_line
		if line.starts_with('pub ') {
			line = line[4..]
		}
		for keyword in batch_type_keywords {
			if !line.starts_with(keyword + ' ') {
				continue
			}
			rest := line[keyword.len + 1..].trim_left(' \t')
			mut end := 0
			for end < rest.len && (rest[end].is_letter() || rest[end].is_digit() || rest[end] == `_`) {
				end++
			}
			// `struct C.Foo` declares a C type.
			if end > 0 && rest[0].is_capital() && !(end < rest.len && rest[end] == `.`) {
				names << rest[..end]
			}
			break
		}
	}
	return names
}

// batch_test_renamed_source returns `source` with every name of a type in `renames` replaced
// by its new name: the names in its code, also in string interpolations, but not text of
// strings or comments, nor names of other modules (`mod.Foo`, `C.Foo`). A name after a dot
// is renamed after anything else, as the embedded field of a struct is named like its type.
fn batch_test_renamed_source(source string, renames map[string]string, prefs &pref.Preferences) string {
	mut files := token.FileSet.new()
	file := files.add_file('batch_test.v', source.len)
	mut lex := scanner.new_scanner(prefs, .normal)
	lex.init(file, source)
	mut modules := ['C', 'JS']
	mut out := []u8{cap: source.len + 64}
	mut copied := 0
	mut previous := token.Token.eof
	mut before_previous := token.Token.eof
	mut before_previous_lit := ''
	mut previous_lit := ''
	mut after_import := false
	for {
		kind := lex.scan()
		if kind == .eof {
			break
		}
		if kind == .key_import {
			after_import = true
		} else if after_import && kind == .name {
			// `import a.b` names the module `b`, `import a.b as c` names it `c`.
			if previous in [.key_import, .dot, .key_as] {
				modules << lex.lit
			}
		} else if after_import && kind !in [.dot, .key_as] {
			after_import = false
		}
		if kind == .name && lex.lit in renames {
			from_module := previous == .dot && before_previous == .name
				&& before_previous_lit in modules
			if !from_module {
				out << source[copied..lex.pos].bytes()
				out << renames[lex.lit].bytes()
				copied = lex.pos + lex.lit.len
			}
		}
		before_previous = previous
		before_previous_lit = previous_lit
		previous = kind
		previous_lit = if kind == .name { lex.lit } else { '' }
	}
	if copied == 0 {
		return source
	}
	out << source[copied..].bytes()
	return out.bytestr()
}
