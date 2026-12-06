module c

// The hoisting pass is a source-to-source rewrite; these tests exercise it
// directly so the pass is covered independently of driver wiring (PR-D).

fn test_c89_hoists_simple_for_declaration() {
	source := 'int main(void) { for (int i = 0; i < 3; i++) { println(i); } return 0; }'
	out := c89_hoist_for_declarations(source)
	assert out.contains('{ int i; for (i = 0; i < 3; i++)'), out
	assert !out.contains('for (int i'), out
	assert out.contains('return 0;'), out
}

fn test_c89_hoists_nested_for_declarations() {
	source := 'for (int i = 0; i < 3; i++) { for (int j = 0; j < 4; j++) { sum += j; } }'
	out := c89_hoist_for_declarations(source)
	assert out.contains('{ int i; for (i = 0;'), out
	assert out.contains('{ int j; for (j = 0;'), out
	assert !out.contains('for (int '), out
}

fn test_c89_hoist_preserves_break_and_continue() {
	source := 'for (int i = 0; i < 3; i++) { if (i == 1) continue; if (i == 2) break; }'
	out := c89_hoist_for_declarations(source)
	assert out.contains('{ int i; for (i = 0;'), out
	assert out.contains('if (i == 1) continue;'), out
	assert out.contains('if (i == 2) break;'), out
}

fn test_c89_hoist_handles_complex_type_and_initializer() {
	source := 'for (unsigned long long idx = start + 1; idx < end; ++idx) { use(idx); }'
	out := c89_hoist_for_declarations(source)
	assert out.contains('{ unsigned long long idx; for (idx = start + 1; idx < end; ++idx)'), out
}

fn test_c89_hoist_handles_single_statement_body() {
	source := 'for (int i = 0; i < 3; i++) use(i);'
	out := c89_hoist_for_declarations(source)
	assert out.contains('{ int i; for (i = 0; i < 3; i++) use(i); }'), out
}

fn test_c89_hoist_leaves_label_and_goto_intact() {
	source := 'goto loop; loop: for (int i = 0; i < 3; i++) { use(i); }'
	out := c89_hoist_for_declarations(source)
	assert out.contains('goto loop; loop: { int i; for (i = 0;'), out
	assert out.contains('}'), out
}

fn test_c89_hoist_skips_strings_and_comments() {
	source := '// for (int fake = 0; fake < 1; fake++) {}\nchar* s = "for (int nope = 0; nope < 1; nope++)";\nfor (int real = 0; real < 1; real++) {}'
	out := c89_hoist_for_declarations(source)
	assert out.contains('// for (int fake = 0;'), out
	assert out.contains('"for (int nope = 0;'), out
	assert out.contains('{ int real; for (real = 0;'), out
}

fn test_c89_hoist_leaves_existing_declaration_free_loop() {
	source := 'for (i = 0; i < 3; i++) { use(i); }'
	out := c89_hoist_for_declarations(source)
	assert out == source, out
}
