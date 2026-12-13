module c

import os

// The hoisting pass is a source-to-source rewrite; these tests exercise it
// directly so the pass is covered independently of driver wiring.

fn test_c89_hoists_simple_for_declaration() {
	source := 'int main(void) { for (int i = 0; i < 3; i++) { println(i); } return 0; }'
	out := c89_hoist_for_declarations(source)
	assert out.contains('{ int i = 0; for (; i < 3; i++)'), out
	assert !out.contains('for (int i'), out
	assert out.contains('return 0;'), out
}

fn test_c89_hoists_nested_for_declarations() {
	source := 'for (int i = 0; i < 3; i++) { for (int j = 0; j < 4; j++) { sum += j; } }'
	out := c89_hoist_for_declarations(source)
	assert out.contains('{ int i = 0; for (;'), out
	assert out.contains('{ int j = 0; for (;'), out
	assert !out.contains('for (int '), out
}

fn test_c89_hoist_preserves_break_and_continue() {
	source := 'for (int i = 0; i < 3; i++) { if (i == 1) continue; if (i == 2) break; }'
	out := c89_hoist_for_declarations(source)
	assert out.contains('{ int i = 0; for (;'), out
	assert out.contains('if (i == 1) continue;'), out
	assert out.contains('if (i == 2) break;'), out
}

fn test_c89_hoist_handles_complex_type_and_initializer() {
	source := 'for (unsigned long long idx = start + 1; idx < end; ++idx) { use(idx); }'
	out := c89_hoist_for_declarations(source)
	assert out.contains('{ unsigned long long idx = start + 1; for (; idx < end; ++idx)'), out
}

fn test_c89_hoist_handles_single_statement_body() {
	source := 'for (int i = 0; i < 3; i++) use(i);'
	out := c89_hoist_for_declarations(source)
	assert out.contains('{ int i = 0; for (; i < 3; i++) use(i); }'), out
}

fn test_c89_hoist_leaves_label_and_goto_intact() {
	source := 'goto loop; loop: for (int i = 0; i < 3; i++) { use(i); }'
	out := c89_hoist_for_declarations(source)
	assert out.contains('goto loop; loop: { int i = 0; for (;'), out
	assert out.contains('}'), out
}

fn test_c89_hoist_skips_strings_and_comments() {
	source := '// for (int fake = 0; fake < 1; fake++) {}\nchar* s = "for (int nope = 0; nope < 1; nope++)";\nfor (int real = 0; real < 1; real++) {}'
	out := c89_hoist_for_declarations(source)
	assert out.contains('// for (int fake = 0;'), out
	assert out.contains('"for (int nope = 0;'), out
	assert out.contains('{ int real = 0; for (;'), out
}

fn test_c89_hoist_leaves_existing_declaration_free_loop() {
	source := 'for (i = 0; i < 3; i++) { use(i); }'
	out := c89_hoist_for_declarations(source)
	assert out == source, out
}

fn test_c89_converts_line_comments_without_touching_literals() {
	source := '// a comment\nchar* s = "// not a comment";\n/* block */ int x; // trailing'
	out := c89_convert_line_comments(source)
	assert out.contains('/* a comment */'), out
	assert out.contains('"// not a comment"'), out
	assert out.contains('/* block */'), out
	assert out.contains('/* trailing */'), out
	assert !out.contains('\n//'), out
}

fn test_c89_compat_file_only_rewrites_c89_and_c90() {
	path := os.join_path(os.vtmp_dir(), 'v3_c89_compat_${os.getpid()}.c')
	source := 'void f(void) { for (int i = 0; i < 3; i++) use(i); }'
	for c_std in ['c89', 'c90', 'c99'] {
		os.write_file(path, source)!
		c89_compat_file(path, c_std)!
		result := os.read_file(path)!
		if c_std == 'c99' {
			assert result == source, result
		} else {
			assert result.contains('{ int i = 0; for (;'), result
		}
	}
	os.rm(path) or {}
}

fn test_c89_hoist_preserves_literals_and_multi_variable_initializers() {
	source := 'for (int i = f(");{"), j = 2; i < j; i++) { puts("}"); /* } */ use(i); } after();'
	out := c89_hoist_for_declarations(source)
	assert out == '{ int i = f(");{"), j = 2; for (; i < j; i++) { puts("}"); /* } */ use(i); } } after();', out
}

fn test_c89_hoist_keeps_unbraced_if_else_and_nested_loops_together() {
	source := 'for (int i = 0; i < 2; i++) if (ok(i)) yes(i); else no(i); after();'
	assert c89_hoist_for_declarations(source) == '{ int i = 0; for (; i < 2; i++) if (ok(i)) yes(i); else no(i); } after();'
	nested := 'for (int i = 0; i < 2; i++) for (int j = 0; j < 3; j++) use(i, j); after();'
	out := c89_hoist_for_declarations(nested)
	assert out == '{ int i = 0; for (; i < 2; i++) { int j = 0; for (; j < 3; j++) use(i, j); } } after();', out
}

fn test_c89_hoist_ignores_macro_definitions_and_non_declarations() {
	source := '#define LOOP for (int hidden = 0; hidden < 2; hidden++)\nfor (a * b; ok; step) use();'
	assert c89_hoist_for_declarations(source) == source
	assert c89_hoist_for_declarations('for (int i = 0; i < 2; i++) {') == 'for (int i = 0; i < 2; i++) {'
}

fn test_c89_extension_check_ignores_strings_and_comments() {
	assert c89_unsupported_extension('puts("typeof(x) ({ x; })"); /* typeof(x) */') == ''
	assert c89_unsupported_extension('typeof(x) value;') == 'typeof'
	assert c89_unsupported_extension('int x = ( /* gap */ { 1; });') == 'statement expression'
}

fn test_c89_comment_conversion_escapes_comment_terminators() {
	assert c89_convert_line_comments('// text */ still comment\nint x;') == '/* text * / still comment */\nint x;'
}

fn test_c89_hoist_keeps_labeled_control_bodies_complete() {
	for body in [
		'if (ok) label: use(i); else other();',
		'while (ok) label: use(i);',
		'do label: use(i); while (ok);',
		'switch (i) case 1 ? 2 : 3: use(i);',
	] {
		source := 'for (int i = 0; i < 2; i++) ' + body + ' after();'
		expected := '{ int i = 0; for (; i < 2; i++) ' + body + ' } after();'
		assert c89_hoist_for_declarations(source) == expected, source
	}
}

fn test_c89_compat_normalizes_continued_comments_before_scanning() {
	path := os.join_path(os.vtmp_dir(), 'v3_c89_comment_' + os.getpid().str() + '.c')
	defer { os.rm(path) or {} }
	for newline in ['\n', '\r\n'] {
		source := '// comment ' + '\\' + newline +
			'for (int i = 0; i < 1; i++)' + newline + 'real();'
		for standard in ['c89', 'gnu89'] {
			os.write_file(path, source)!
			c89_compat_file(path, standard)!
			result := os.read_file(path)!
			assert result.contains('for (int i = 0; i < 1; i++) */'), result
			assert result.ends_with('real();'), result
			assert !result.contains('real(); }'), result
		}
	}
}

fn test_c89_comment_conversion_escapes_spliced_terminators() {
	for newline in ['\n', '\r\n'] {
		source := '// text *' + '\\' + newline + '/ still_comment\nnext();'
		assert c89_convert_line_comments(source) == '/* text * / still_comment */\nnext();'
	}
}

fn test_c89_hoist_rewrites_loops_inside_gnu_initializers() {
	source := 'for (int i = ({ for (int j = 0; j < 2; j++) use(j); 0; }); i < 2; i++) use(i);'
	expected := '{ int i = ({ { int j = 0; for (; j < 2; j++) use(j); } 0; }); for (; i < 2; i++) use(i); }'
	assert c89_hoist_for_declarations(source) == expected
}
