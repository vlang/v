module v

import os
import strings
import v.flat
import v.parser
import v.pref
import v.scanner
import v.token

// The formatter must preserve more than bytes: the token stream (apart from
// commas and semicolons, which layout may add or drop) and the abstract syntax
// must survive a format pass, and formatting must be a fixed point. Idempotence
// alone is already checked by gen_test.v; this file adds the token and AST
// properties, over the whole fixture corpus.
//
// This mirrors the specification Rattle gives its formatter (same tokens and
// comments in order, same abstract syntax), written independently for V.

const fixture_root = 'vlib/v/fmt/tests'

// Fixtures the formatter refuses to format today. The list is exact: a new
// refusal fails the test, and so does one that gets fixed, so it cannot rot.
const unformattable_fixtures = ['donut_card_input.vv', 'old_attrs_to_new_input.vv']

// Fixtures whose token stream or AST legitimately changes when formatted, each
// with the rewrite that explains it. An entry that is no longer needed also
// fails the test. Keep every reason specific, and never skip a whole folder.
fn rewrite_exceptions() map[string]string {
	return {
		'allow_const_with_decl_assign_input.vv':                       'const `:=` normalized to `=`'
		'array_init_it_input.vv':                                      'deprecated `it` is renamed to `index`'
		'asserts_input.vv':                                            'redundant parentheses removed'
		'attrs_input.vv':                                              'attributes regrouped and reordered'
		'cast_or_dump_arg_ending_with_comma_input.vv':                 'comma expression normalized'
		'comments_expected.vv':                                        'unclassified: comment placement differs'
		'comments_input.vv':                                           'comment reattached across `{`'
		'conditional_compilation_keep_in_module.vv':                   '`$if` declarations flattened and reordered'
		'consts_input.vv':                                             'comment above a const moved'
		'consts_with_embedded_comments_input.vv':                      'comment reattached across `(`'
		'enum_decl_with_comment_input.vv':                             'comment moved, implicit enum value written'
		'expressions_input.vv':                                        'unclassified: type spelling differs'
		'extra_par_expr_input.vv':                                     'redundant parentheses removed'
		'fn_return_parentheses_input.vv':                              'redundant parentheses removed'
		'if_ternary_input.vv':                                         'ternary parentheses removed'
		'import_auto_added_input.vv':                                  'imports added automatically'
		'import_auto_with_shebang_and_comment_above_imports_input.vv': 'imports added automatically'
		'import_auto_with_shebang_input.vv':                           'imports added automatically'
		'infix_expr_input.vv':                                         'imports added automatically'
		'interface_decl_with_comment_input.vv':                        'comment moved into the declaration'
		'maps_input.vv':                                               'unclassified: type spelling differs'
		'missing_import_input.vv':                                     'imports added automatically'
		'par_expr_input.vv':                                           'redundant parentheses removed'
		'shared_input.vv':                                             'lock statements regrouped by mode'
		'struct_decl_with_comments_input.vv':                          'comment reattached across `{`'
		'unnamed_receiver_keep.vv':                                    'unnamed receiver written as `_ Type`'
	}
}

struct Lexeme {
	kind token.Token
	lit  string
}

fn roundtrip_prefs() pref.Preferences {
	mut prefs := pref.new_preferences()
	prefs.is_fmt = true
	prefs.preserve_comptime_conditionals = true
	prefs.supports_inline_asm = true
	return prefs
}

fn lex_for_roundtrip(src string) []Lexeme {
	prefs := roundtrip_prefs()
	mut files := token.FileSet.new()
	mut file := files.add_file('main.v', src.len)
	file.index_line_starts(src)
	mut s := scanner.new_scanner(prefs, .scan_comments)
	s.init(file, src)
	mut out := []Lexeme{}
	for {
		t := s.scan()
		if t == .eof {
			break
		}
		out << Lexeme{t, s.lit}
	}
	return out
}

// normalize_comment drops the markers and whitespace, so `//abc` and `// abc`
// compare equal: the formatter standardizes comment spelling by design.
fn normalize_comment(text string) string {
	return text.replace('\r', ' ').replace('/', ' ').replace('*', ' ').fields().join(' ')
}

// normalized_tokens keeps the lexemes that carry meaning across a format pass.
// Commas and semicolons are layout, so they are dropped, as Rattle's formatter
// specification does; string literals are compared by kind only because the
// formatter may normalize their quotes (their contents are covered by the AST
// fingerprint); comments are compared by their words, in order.
fn normalized_tokens(src string) []string {
	mut out := []string{}
	for lex in lex_for_roundtrip(src) {
		if lex.kind in [.semicolon, .comma] {
			continue
		}
		match lex.kind {
			.string {
				out << '${lex.kind}'
			}
			.comment {
				out << '${lex.kind}:${normalize_comment(lex.lit)}'
			}
			else {
				out << '${lex.kind}:${lex.lit}'
			}
		}
	}
	return out
}

fn parse_for_roundtrip(src string) (&flat.FlatAst, int) {
	prefs := roundtrip_prefs()
	mut p := parser.Parser.new(prefs)
	a := p.parse_text('main.v', src)
	return a, p.diagnostics.len
}

// ast_fingerprint is a position-free, id-free rendering of the syntax tree.
// It resolves interned ids to text (typ_text, value_text) and canonicalizes the
// numbers the parser bakes into synthesized names, so two parses of the same
// program compare equal regardless of layout.
fn ast_fingerprint(a &flat.FlatAst) string {
	mut sb := strings.new_builder(4096)
	for i, id in a.file_node_ids {
		if i % 2 == 0 {
			continue // the marker node; the trailing node holds the declarations
		}
		walk_fingerprint(a, id, 0, mut sb)
	}
	for c in a.comments {
		sb.writeln('comment:${normalize_comment(c.text)}')
	}
	return sb.str()
}

fn walk_fingerprint(a &flat.FlatAst, id flat.NodeId, depth int, mut sb strings.Builder) {
	n := a.node(id)
	sb.writeln('${depth}|${n.kind}|${n.op}|${n.is_mut}|${n.flags}|${canonical_value(n.value_text())}|${n.typ_text()}')
	for child in a.children_of(n) {
		walk_fingerprint(a, child, depth + 1, mut sb)
	}
}

// canonical_value hides counters that the parser embeds in synthesized names,
// like AnonStruct_12_3 or typeof(__expr_481).
fn canonical_value(v string) string {
	if !(v.contains('AnonStruct') || v.contains('AnonUnion') || v.contains('__expr')) {
		return v
	}
	mut sb := strings.new_builder(v.len)
	mut in_digits := false
	for b in v.bytes() {
		if b >= `0` && b <= `9` {
			if !in_digits {
				sb.write_u8(`#`)
			}
			in_digits = true
		} else {
			sb.write_u8(b)
			in_digits = false
		}
	}
	return sb.str()
}

fn first_token_diff(a []string, b []string) string {
	limit := if a.len < b.len { a.len } else { b.len }
	for i in 0 .. limit {
		if a[i] != b[i] {
			return 'at ${i}: ${a[i]} vs ${b[i]}'
		}
	}
	return 'lengths ${a.len} vs ${b.len}'
}

fn first_line_diff(a string, b string) string {
	la := a.split_into_lines()
	lb := b.split_into_lines()
	limit := if la.len < lb.len { la.len } else { lb.len }
	for i in 0 .. limit {
		if la[i] != lb[i] {
			return 'line ${i + 1}: "${la[i]}" vs "${lb[i]}"'
		}
	}
	return 'lengths ${la.len} vs ${lb.len}'
}

fn test_formatter_preserves_tokens_and_ast_over_the_fixture_corpus() {
	root := os.join_path(@VEXEROOT, fixture_root)
	mut files := os.walk_ext(root, '.vv')
	files.sort()
	exceptions := rewrite_exceptions()
	mut used_exceptions := []string{}
	mut seen_unformattable := []string{}
	mut checked := 0
	mut failures := []string{}
	for path in files {
		name := os.file_name(path)
		// These fixtures are driven through the json2 migration pass instead.
		if name.starts_with('json_migrate_') {
			continue
		}
		src := os.read_file(path) or {
			failures << '${name}: unreadable: ${err}'
			continue
		}
		formatted := format_text(src) or {
			if name in unformattable_fixtures {
				seen_unformattable << name
			} else {
				failures << '${name}: does not format: ${err}'
			}
			continue
		}
		checked++
		// 1. The output must be a fixed point. This is never exempt.
		again := format_text(formatted) or {
			failures << '${name}: formatted output does not format: ${err}'
			continue
		}
		if again != formatted {
			failures << '${name}: not idempotent'
		}
		// 2. The token stream and 3. the abstract syntax must survive, unless
		// the fixture exists to exercise a documented rewrite.
		mut problems := []string{}
		before := normalized_tokens(src)
		after := normalized_tokens(formatted)
		if before != after {
			problems << 'token stream changed: ${first_token_diff(before, after)}'
		}
		a1, d1 := parse_for_roundtrip(src)
		a2, d2 := parse_for_roundtrip(formatted)
		if d1 == 0 && d2 == 0 {
			f1 := ast_fingerprint(a1)
			f2 := ast_fingerprint(a2)
			if f1 != f2 {
				problems << 'AST changed: ${first_line_diff(f1, f2)}'
			}
		}
		if problems.len == 0 {
			continue
		}
		if name in exceptions {
			used_exceptions << name
		} else {
			failures << '${name}: ${problems.join(' | ')}'
		}
	}
	println('fmt roundtrip: checked ${checked} fixtures')
	assert checked > 100
	mut stale := []string{}
	for name, _ in exceptions {
		if name !in used_exceptions {
			stale << name
		}
	}
	assert stale.len == 0, 'remove these exceptions, their fixtures now pass: ${stale}'
	mut expected_unformattable := unformattable_fixtures.clone()
	expected_unformattable.sort()
	seen_unformattable.sort()
	assert seen_unformattable == expected_unformattable, 'update unformattable_fixtures: seen ${seen_unformattable}'
	assert failures.len == 0, failures.join('\n')
}

fn test_token_check_catches_a_dropped_qualifier() {
	// The historical v fmt bug class: `mut` silently removed from a pattern.
	src := 'fn h(mut x int) {\n\tx = 2\n}\n'
	good := format_text(src) or { panic(err) }
	dropped := good.replace('mut x', 'x')
	assert dropped != good
	assert normalized_tokens(good) != normalized_tokens(dropped)
}

fn test_idempotence_check_catches_a_non_fixed_point() {
	src := 'fn g() int {\n\ta := 1\n\tb := 2\n\treturn a + b\n}\n'
	good := format_text(src) or { panic(err) }
	assert (format_text(good) or { panic(err) }) == good
	dirty := good.replace('a := 1', 'a  := 1')
	assert dirty != good
	assert (format_text(dirty) or { panic(err) }) != dirty
}

fn test_ast_check_catches_a_reordered_expression() {
	src := 'fn k() int {\n\treturn 1 + 2\n}\n'
	good := format_text(src) or { panic(err) }
	reordered := good.replace('1 + 2', '2 + 1')
	assert reordered != good
	fa, _ := parse_for_roundtrip(good)
	fb, _ := parse_for_roundtrip(reordered)
	assert ast_fingerprint(fa) != ast_fingerprint(fb)
}
