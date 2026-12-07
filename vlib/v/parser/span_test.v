module parser

import os
import v.flat
import v.pref
import v.token

// Parses `src` on its own and returns the flat AST plus the exact bytes the
// parser saw, so a node's [offset, end) span can be checked against the source.
fn parse_span_source(name string, src string) (&flat.FlatAst, string) {
	path := os.join_path(os.temp_dir(), 'v3_span_${name}_${os.getpid()}.v')
	os.write_file(path, src) or { panic(err) }
	mut p := Parser.new(pref.new_preferences())
	ast := p.parse_file(path)
	content := os.read_file(path) or { panic(err) }
	os.rm(path) or {}
	return ast, content
}

fn parse_span_text(filename string, src string) &flat.FlatAst {
	mut p := Parser.new(pref.new_preferences())
	return p.parse_text(filename, src)
}

fn span_text(src string, node flat.Node) string {
	if !node.pos.is_valid() || node.pos.offset < 0 || node.pos.end > src.len
		|| node.pos.end < node.pos.offset {
		return ''
	}
	return src[node.pos.offset..node.pos.end]
}

fn test_enum_backing_storage_is_separate_from_attribute_metadata() {
	ast := parse_span_text('enum_backing_storage.v', 'enum Bare { one }
@[json_as_number]
enum Number as u64 { one }
@[json_as_number]
enum Marked { one }
')
	enums := ast.nodes.filter(it.kind == .enum_decl)
	assert enums.len == 3
	assert enums[0].enum_backing_type_id() == 0
	assert enums[0].generic_params().len == 0
	assert enums[1].enum_backing_type_id() == flat.source_type_u64
	assert enums[1].generic_params() == ['json_as_number']
	assert enums[2].enum_backing_type_id() == 0
	assert enums[2].generic_params() == ['json_as_number']
}

fn test_keyword_module_import_keeps_source_alias() {
	ast, _ := parse_span_source('keyword_module_imports', 'import type\nimport pkg.type\nimport type.bar\nimport foo as renamed\n')
	imports := ast.nodes.filter(it.kind == .import_decl)
	assert imports.len == 4
	assert imports[0].value == 'type'
	assert imports[0].typ_text() == 'type'
	assert imports[1].value == 'pkg.type'
	assert imports[1].typ_text() == 'type'
	assert imports[2].value == 'type.bar'
	assert imports[2].typ_text() == 'bar'
	assert imports[3].value == 'foo'
	assert imports[3].typ_text() == 'renamed'
}

fn test_keyword_top_level_module_declaration_uses_name() {
	ast, _ := parse_span_source('keyword_module_declaration', 'module type\npub fn value() int { return 1 }\n')
	modules := ast.nodes.filter(it.kind == .module_decl)
	assert modules.len == 1
	assert modules[0].value == 'type'
}

fn test_module_declarations_reject_at_escapes() {
	for source in ['module @foo\n', 'module @type\n'] {
		mut p := Parser.new(pref.new_preferences())
		p.parse_text('module_declaration_escapes.v', source)
		assert p.diagnostics.str().contains('module names cannot use `@` escapes'), p.diagnostics.str()
	}
}

fn test_module_paths_reject_at_escapes() {
	path := os.join_path(os.temp_dir(), 'v3_module_escapes_${os.getpid()}.v')
	defer {
		os.rm(path) or {}
	}
	for source in ['module main\nimport @foo as foo\n', 'module main\nimport pkg.@FN\n'] {
		os.write_file(path, source)!
		mut p := Parser.new(pref.new_preferences())
		_ := p.parse_file(path)
		assert p.diagnostics.str().contains('module names cannot use `@` escapes'), p.diagnostics.str()
	}
}

fn test_parenthesized_match_statement_accepts_newline_before_block() {
	source := 'fn main() {\n\tmatch (2)\n\t{\n\t\t2 {}\n\t\telse {}\n\t}\n}\n'
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_text('parenthesized_match_newline.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert a.nodes.count(it.kind == .match_stmt) == 1
}

fn test_or_block_accepts_newline_after_result_expression() {
	path := os.join_path(os.temp_dir(), 'v3_newline_or_block_${os.getpid()}.v')
	os.write_file(path, 'fn result_value() !int {
	return 42
}

fn main() {
	value := result_value()
		or { return }
	result_value()
		or { return }
	match result_value() {
		42 {}
		else {}
	}
		or { return }
	if true {
		result_value()
	} else {
		result_value()
	}
		or { return }
	assert value == 42
}
') or { panic(err) }
	defer {
		os.rm(path) or {}
	}
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert a.nodes.count(it.kind == .or_expr) == 4
}

fn test_statement_map_literals_accept_compound_keys() {
	ast, _ := parse_span_source('statement_map_compound_keys', "fn make_key() string {
	return 'key'
}

fn main() {
	{make_key(): 1}
	{('key'): 2}
	{
		make_key(): 3
	}
}
")
	map_inits := ast.nodes.filter(it.kind == .map_init)
	assert map_inits.len == 3
	assert map_inits.all(it.children_count == 2)
}

fn test_standalone_block_preserves_leading_label() {
	ast, _ := parse_span_source('standalone_block_label', "fn main() {
	{
		retry: println('x')
	}
}
")
	labels := ast.nodes.filter(it.kind == .label_stmt)
	assert labels.len == 1
	assert labels[0].value == 'retry'
	assert ast.nodes.all(it.kind != .map_init)
}

fn test_supported_unix_comptime_aliases_have_no_diagnostics() {
	path := os.join_path(os.temp_dir(), 'v3_comptime_unix_aliases_${os.getpid()}.v')
	os.write_file(path, "fn main() {
	\$if unix {
		println('unix')
	}
	\$if posix {
		println('posix')
	}
}
") or {
		panic(err)
	}
	defer {
		os.rm(path) or {}
	}
	mut p := Parser.new(pref.new_preferences())
	p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
}

fn test_parser_and_parallel_remap_keep_file_ids_beyond_u16() {
	path := os.join_path(os.temp_dir(), 'v3_wide_file_id_${os.getpid()}.v')
	os.write_file(path, 'fn main() {}\n') or { panic(err) }
	defer {
		os.rm(path) or {}
	}
	wide_file_id := int(max_u16) + 1
	mut p := Parser.new(pref.new_preferences())
	p.next_file_id = wide_file_id
	a := p.parse_file(path)
	assert wide_file_id in a.source_files
	assert a.nodes.any(it.pos.id == wide_file_id)

	remapped := remap_worker_pos(token.new_span(wide_file_id, 1, 2), wide_file_id, wide_file_id + 1, 1)
	assert remapped.id == wide_file_id + 1
}

fn test_attribute_before_module_preserves_qualified_noreturn_name() {
	path := os.join_path(os.temp_dir(), 'v3_module_attribute_${os.getpid()}.v')
	os.write_file(path, '@[has_globals]
module decorated

@[noreturn]
fn stop() {
	exit(1)
}
') or {
		panic(err)
	}
	defer {
		os.rm(path) or {}
	}
	mut p := Parser.new(pref.new_preferences())
	p.parse_file(path)
	assert 'decorated.stop' in p.a.noreturn_fns
}

fn test_module_qualified_double_pointer_cast_is_one_cast_expression() {
	ast, _ := parse_span_source('module_pointer_cast', 'import v.ast

fn cast_file(raw voidptr) &ast.File {
	return unsafe { *(&&ast.File(raw)) }
}
')
	mut saw := false
	for node in ast.nodes {
		if node.kind == .cast_expr && node.value_text() == '&&ast.File' {
			saw = true
		}
	}
	assert saw
}

fn test_interpolation_segment_preserves_escaped_trailing_quote() {
	assert strip_interp_quotes(r'\"', `"`) == '"'
	assert strip_interp_quotes('tail"', `"`) == 'tail'
	assert strip_interp_quotes(r'\\"', `"`) == '\\'
}

// Literal nodes must carry their own span, not the span of the token that
// happens to follow them after p.next().
fn test_literal_nodes_span_their_own_source() {
	src := 'fn main() {
	n := 12345
	c := `q`
	b := true
	_ = n
	_ = c
	_ = b
}
'
	ast := parse_span_text('literals.v', src)
	mut saw_number := false
	mut saw_char := false
	mut saw_bool := false
	for node in ast.nodes {
		match node.kind {
			.int_literal {
				if node.value == '12345' {
					saw_number = true
					assert span_text(src, node) == '12345'
				}
			}
			.char_literal {
				saw_char = true
				assert span_text(src, node) == '`q`'
			}
			.bool_literal {
				if node.value == 'true' {
					saw_bool = true
					assert span_text(src, node) == 'true'
				}
			}
			else {}
		}
	}
	assert saw_number
	assert saw_char
	assert saw_bool
}

// Identifiers span the name, and postfix `++`/`--` span operand..operator, so a
// C-style for post clause and its wrapping block are positioned at the code, not
// at the following token.
fn test_c_style_for_post_clause_spans() {
	src := 'fn main() {
	n := 5
	for i, j := 0, 0; i < n; i++, j++ {
		println(i + j)
	}
}
'
	mut p := Parser.new(pref.new_preferences())
	ast := p.parse_text('for_post.v', src)
	mut saw_ident := false
	mut saw_postfix := false
	mut saw_block := false
	mut stmt_spans := []string{}
	for node in ast.nodes {
		if node.kind == .ident && node.value == 'i' && span_text(src, node) == 'i' {
			saw_ident = true
		} else if node.kind == .postfix && node.op == .inc && span_text(src, node) == 'i++' {
			saw_postfix = true
		} else if node.kind == .expr_stmt {
			stmt_spans << span_text(src, node)
		} else if node.kind == .block && node.children_count == 2
			&& span_text(src, node) == 'i++, j++' {
			saw_block = true
		}
	}
	assert saw_ident
	assert saw_postfix
	assert saw_block
	// Each post expression is wrapped in its own statement spanning just that
	// expression, not the whole comma-separated clause.
	assert 'i++' in stmt_spans
	assert 'j++' in stmt_spans
	assert stmt_spans.filter(it == 'i++, j++').len == 0
}

fn test_postfix_comment_newline_starts_next_parenthesized_statement() {
	src := 'fn main() {
	mut p := &int(0)
	p++ // advance the pointer
	(*p) += 2
}
'
	mut parser := Parser.new(pref.new_preferences())
	ast := parser.parse_text('postfix_comment_newline.v', src)
	mut saw_postfix := false
	mut saw_assignment := false
	for node in ast.nodes {
		if node.kind == .postfix && node.op == .inc && span_text(src, node) == 'p++' {
			saw_postfix = true
		}
		if node.kind == .assign && node.op == .plus_assign {
			saw_assignment = true
		}
		if node.kind == .call && node.children_count > 0 {
			callee := ast.child_node(&node, 0)
			assert callee.kind != .postfix
		}
	}
	assert saw_postfix
	assert saw_assignment
}

// Array cast expressions (`[N]T(x)`, `[]T(x)`) are built after the `[N]T`/`[]T`
// prefix and `(x)` are consumed, so they must span from the opening `[` — the
// fixed-array variant builds its node directly on the flat AST and previously had
// no span at all.
fn test_array_cast_spans_from_bracket() {
	src := 'fn main() {
	p := unsafe { nil }
	a := [3]int(p)
	b := []int(p)
	_ = a
	_ = b
}
'
	ast := parse_span_text('array_cast.v', src)
	mut spans := []string{}
	for node in ast.nodes {
		if node.kind == .cast_expr && node.value_text().contains('int') {
			spans << span_text(src, node)
		}
	}
	assert '[3]int(p)' in spans
	assert '[]int(p)' in spans
}

fn test_mut_channel_element_type_is_preserved() {
	ast, _ := parse_span_source('mut_channel', 'struct Item {}
fn consume(chs []chan mut Item) {}
')
	mut found := false
	for node in ast.nodes {
		if node.kind == .param && node.value == 'chs' {
			found = true
			assert node.typ_text() == '[]chan mut Item'
		}
	}
	assert found
}

// Dynamic array initializers (`[]T{...}`) are parsed after the `[]T` prefix is
// consumed, so the array_init node must span from the opening `[`, not the `{`.
fn test_dynamic_array_init_spans_from_bracket() {
	src := 'fn main() {
	a := []int{len: 3, init: 0}
	_ = a
}
'
	ast := parse_span_text('array_init.v', src)
	mut saw := false
	for node in ast.nodes {
		if node.kind == .array_init && node.value_text() == 'int' {
			saw = true
			assert span_text(src, node) == '[]int{len: 3, init: 0}'
		}
	}
	assert saw
}

// Call nodes are completed after the closing `)` is consumed, so they must be
// anchored at the callee — the checker reports unknown-function diagnostics on
// the call node, which should point at the call, not the following token. For
// selector method calls (`recv.method()`) the callee is a `.selector`, which
// must itself span `recv.method` so the call covers the whole `recv.method()`.
fn test_call_node_spans_from_callee() {
	src := 'struct Obj { x int }
fn main() {
	missing()
	x := foo(1, 2)
	o := Obj{x: 1}
	y := o.missing(1, 2)
	_ = x
	_ = y
}
'
	ast := parse_span_text('call.v', src)
	mut call_spans := []string{}
	mut selector_spans := []string{}
	for node in ast.nodes {
		if node.kind == .call {
			call_spans << span_text(src, node)
		} else if node.kind == .selector {
			selector_spans << span_text(src, node)
		}
	}
	assert 'missing()' in call_spans
	assert 'foo(1, 2)' in call_spans
	assert 'o.missing(1, 2)' in call_spans
	assert 'o.missing' in selector_spans
}

fn test_keyword_identifiers_keep_declaration_names_and_spans() {
	src := 'fn info(type int) int {
	return type
}
fn main() {
	type := 3
	for type in [1, 2] {
		println(type)
	}
	println(type)
}
'
	ast := parse_span_text('keyword_ident.v', src)
	mut saw_param := false
	mut saw_decl := false
	mut saw_loop := false
	mut type_ident_count := 0
	for node in ast.nodes {
		if node.kind == .param && node.value == 'type' && node.typ_text() == 'int' {
			saw_param = true
		}
		if node.kind == .ident && node.value == 'type' {
			type_ident_count++
			assert span_text(src, node) == 'type'
		}
		if node.kind == .decl_assign && node.children_count >= 2 {
			lhs := ast.nodes[int(ast.children[int(node.children_start)])]
			if lhs.kind == .ident && lhs.value == 'type' {
				saw_decl = true
			}
		}
		if node.kind == .for_in_stmt && node.children_count >= 3 {
			key := ast.nodes[int(ast.children[int(node.children_start)])]
			if key.kind == .ident && key.value == 'type' {
				saw_loop = true
			}
		}
	}
	assert saw_param
	assert saw_decl
	assert saw_loop
	assert type_ident_count >= 5
}

fn test_shared_keyword_identifier_in_mut_declaration() {
	src := 'fn main() {
	mut shared := [1]
	shared[0]++
	_ = shared[0]
	shared()
	shared?
	shared!
	_ = shared & 1
	shared type := 1
	println(shared type)
	x := shared
	println(x)
	y := shared
	if true {
		println(y)
	}
	println(shared)
}
'
	ast := parse_span_text('shared_keyword_ident.v', src)
	mut shared_spans := []string{}
	for node in ast.nodes {
		if node.kind == .ident && node.value == 'shared' {
			shared_spans << span_text(src, node)
		}
	}
	assert shared_spans.len >= 7, shared_spans.str()
	assert shared_spans.all(it == 'shared')
	assert ast.nodes.any(it.kind == .if_expr)
}

fn test_shared_keyword_identifier_in_fn_literal_capture() {
	ast := parse_span_text('shared_fn_literal_capture.v', 'fn main() {
	shared := 1
	callback := fn [shared] () {
		println(shared)
	}
	callback()
}
')
	mut saw_capture := false
	for node in ast.nodes {
		if node.kind != .fn_literal || node.children_count == 0 {
			continue
		}
		capture := ast.child_node(&node, 0)
		if capture.kind == .ident && capture.value == 'shared' {
			saw_capture = true
		}
	}
	assert saw_capture
}

fn test_shared_keyword_identifier_as_parameter_name() {
	ast := parse_span_text('shared_parameter_name.v', 'fn id(shared int) int {
	return shared
}
')
	assert ast.nodes.any(it.kind == .param && it.value == 'shared' && it.typ_text() == 'int' && !it.is_mut)
	grouped_ast := parse_span_text('grouped_shared_parameter_name.v', 'fn pair(shared, other int) int {
	return shared + other
}
')
	assert grouped_ast.nodes.any(it.kind == .param && it.value == 'shared' && it.typ_text() == 'int' && !it.is_mut)
	assert grouped_ast.nodes.any(it.kind == .param && it.value == 'other' && it.typ_text() == 'int' && !it.is_mut)
}

fn test_grouped_struct_fields_start_at_their_own_names() {
	src := 'struct Pair {
	first, second, byte u8
	inner struct {
		x, y int
	}
}
'
	ast := parse_span_text('grouped_struct_fields.v', src)
	for name in ['first', 'second', 'byte', 'x', 'y'] {
		fields := ast.nodes.filter(it.kind == .field_decl && it.value == name)
		assert fields.len == 1, name
		assert src[fields[0].pos.offset..].starts_with(name), '${name}: ${span_text(src, fields[0])}'
	}
}

fn test_multiline_shared_call_argument_stays_a_modifier() {
	ast, _ := parse_span_source('multiline_shared_argument', 'struct Box {}

fn consume(shared value Box) {}

fn main() {
	value := Box{}
	consume(shared
		value)
}
')
	mut saw_shared_prefix := false
	for node in ast.nodes {
		if node.kind == .prefix && node.value == 'shared' && node.children_count == 1 {
			child := ast.nodes[int(ast.children[int(node.children_start)])]
			if child.kind == .ident && child.value == 'value' {
				saw_shared_prefix = true
			}
		}
	}
	assert saw_shared_prefix
}

// Address-of expressions (`&Foo{}`, `&[]T{}`, `&T(x)`) span from the `&` through
// the whole operand; the pointer/array-init variants build their nodes directly
// on the flat AST, so they must still carry a valid, full span.
fn test_address_of_prefix_spans_from_ampersand() {
	src := 'struct Foo { x int }
fn main() {
	a := &[]int{len: 1}
	b := &Foo{x: 1}
	c := &int(0)
	_ = a
	_ = b
	_ = c
}
'
	ast := parse_span_text('addr_of.v', src)
	mut spans := []string{}
	for node in ast.nodes {
		if (node.kind == .prefix && node.op == .amp)
			|| (node.kind == .cast_expr && node.value_text().starts_with('&')) {
			spans << span_text(src, node)
		}
	}
	assert '&[]int{len: 1}' in spans
	assert '&Foo{x: 1}' in spans
	assert '&int(0)' in spans
}

// Prefix expressions span from the operator to the end of their operand.
fn test_prefix_expression_spans_operator_to_operand() {
	src := 'fn main() {
	m := -42
	_ = m
}
'
	ast := parse_span_text('prefix.v', src)
	mut saw_prefix := false
	for node in ast.nodes {
		if node.kind == .prefix {
			saw_prefix = true
			assert span_text(src, node) == '-42'
		}
	}
	assert saw_prefix
}

// Slice range bounds must span the whole `low..high`, including open-low ranges
// (`..high` / `..`) whose synthetic low bound has no span — those anchor at the
// `..` token rather than collapsing onto the high bound or the closing `]`.
fn test_slice_range_bounds_span_full_range() {
	src := 'fn main() {
	xs := [1, 2, 3, 4]
	a := xs[..2]
	b := xs[..]
	c := xs[1..3]
	d := xs[1..]
	_ = a
	_ = b
	_ = c
	_ = d
}
'
	ast := parse_span_text('ranges.v', src)
	mut ranges := []string{}
	for node in ast.nodes {
		if node.kind == .range {
			ranges << span_text(src, node)
		}
	}
	assert '..2' in ranges
	assert '..' in ranges
	assert '1..3' in ranges
	assert '1..' in ranges
}

// Inferred-size fixed array literals (`[..]T[...]`) build their array/postfix
// nodes only after the value list is consumed, so they must span from the outer
// opening `[` rather than the following token, and each inner row must span from
// its own opening `[`.
fn test_inferred_fixed_array_spans_from_opening_bracket() {
	src := 'fn main() {
	a := [..]int[1, 2, 3]
	b := [..][..]int[[1], [2, 3]]
	_ = a
	_ = b
}
'
	ast := parse_span_text('inferred_fixed.v', src)
	mut saw_a := false
	mut saw_b := false
	mut saw_row := false
	for node in ast.nodes {
		if node.kind != .postfix || !node.typ_text().starts_with('[') {
			continue
		}
		t := span_text(src, node)
		if t == '[..]int[1, 2, 3]' {
			saw_a = true
		} else if t == '[..][..]int[[1], [2, 3]]' {
			saw_b = true
		} else if t == '[2, 3]' {
			// an inner row of `b`, spanning from its own `[`
			saw_row = true
		}
	}
	assert saw_a
	assert saw_b
	assert saw_row
}

// Explicit fixed-array value literals (`[N]T[...]`) are parsed after the `[N]T`
// prefix is consumed, so the array_literal node must span from the outer opening
// `[` of the type prefix, not just the value list.
fn test_explicit_fixed_array_value_literal_spans_from_type_prefix() {
	src := 'fn main() {
	a := [3]int[1, 2, 3]
	_ = a
}
'
	ast := parse_span_text('fixed_value.v', src)
	mut saw := false
	for node in ast.nodes {
		if node.kind == .array_literal && node.typ_text() == '[3]int' {
			saw = true
			assert span_text(src, node) == '[3]int[1, 2, 3]'
		}
	}
	assert saw
}

// A postfix `!` fixed-array literal (`[1, 2, 3]!`) must keep the `!` on the
// `.postfix` parent: the child `.array_literal` spans only `[1, 2, 3]`, while the
// postfix spans the whole `[1, 2, 3]!`.
fn test_postfix_fixed_array_literal_excludes_bang_from_child() {
	src := 'fn main() {
	a := [1, 2, 3]!
	b := [42]!
	_ = a
	_ = b
}
'
	ast := parse_span_text('bang.v', src)
	mut literals := []string{}
	mut postfixes := []string{}
	for node in ast.nodes {
		if node.kind == .array_literal {
			literals << span_text(src, node)
		} else if node.kind == .postfix && node.op == .not {
			postfixes << span_text(src, node)
		}
	}
	assert '[1, 2, 3]' in literals
	assert '[42]' in literals
	assert '[1, 2, 3]!' in postfixes
	assert '[42]!' in postfixes
}

// The `$compile_error(...)` sentinel call is a compiler-only `.call` node that
// the checker reports diagnostics against, so it must carry the directive's span
// (from the leading `$`) rather than a zero position.
fn test_compile_error_sentinel_call_has_directive_span() {
	ast, src := parse_span_source('compile_error', 'fn main() {
	\$compile_error("boom")
}
')
	mut saw := false
	for node in ast.nodes {
		if node.kind == .call && node.value == '__v_compile_error' {
			saw = true
			assert node.pos.is_valid()
			assert span_text(src, node) == '\$compile_error("boom")'
		}
	}
	assert saw
}

// Lambda nodes are built directly on the flat AST; they must still receive a
// valid span covering the whole lambda rather than a zero position.
fn test_lambda_nodes_have_valid_spans() {
	ast, src := parse_span_source('lambda', 'fn main() {
	f := |it| it + 7
	_ = f
}
')
	mut saw_lambda := false
	for node in ast.nodes {
		if node.kind == .lambda_expr {
			saw_lambda = true
			assert node.pos.is_valid()
			assert span_text(src, node) == '|it| it + 7'
		}
	}
	assert saw_lambda
}

// `$match` is valid in expression position. It must consume every branch before
// the enclosing declaration continues, otherwise later patterns are parsed as
// stray function-body statements and the real `return` is lost.
fn test_comptime_match_expression_consumes_all_branches() {
	ast, _ := parse_span_source('comptime_match_expr', 'fn choose[T]() int {
	value := \$match T.unaliased_typ {
		int { 1 }
		\$float { 2 }
		\$else { 3 }
	}
	return value
}
')
	mut saw := false
	for node in ast.nodes {
		if node.kind != .fn_decl || node.value != 'choose' {
			continue
		}
		saw = true
		assert node.children_count == 2
		decl := ast.child_node(&node, 0)
		ret := ast.child_node(&node, 1)
		assert decl.kind == .decl_assign
		assert ret.kind == .return_stmt
		assert decl.children_count == 2
		rhs := ast.child_node(decl, 1)
		assert rhs.kind == .comptime_if
	}
	assert saw
}

fn test_comptime_type_accessor_initializers_stay_single_expressions() {
	ast, _ := parse_span_source('comptime_type_init', 'struct Box[T] {}

fn make_zero[T](x ?T) {
	_ := typeof(x).payload_type{}
	_ := \$zero([]typeof(x).payload_type{})
	_ := \$zero([][]int{})
	_ := \$zero([]?int{})
	_ := \$zero([]Box[int]{})
	_ := \$new([]Box[string]{})
}
')
	mut saw_fn := false
	mut marker_count := 0
	mut new_marker_count := 0
	mut saw_array_target := false
	mut saw_accessor_array_target := false
	mut saw_nested_array_target := false
	mut saw_optional_array_target := false
	mut saw_generic_array_target := false
	mut saw_generic_new_array_target := false
	for node in ast.nodes {
		if node.kind == .fn_decl && node.value == 'make_zero' {
			saw_fn = true
			assert node.children_count == 7
			assert ast.child_node(&node, 0).kind == .param
			assert ast.child_node(&node, 1).kind == .decl_assign
			assert ast.child_node(&node, 2).kind == .decl_assign
		}
		if node.kind == .string_literal && node.value in ['__v3_comptime_zero', '__v3_comptime_new']
			&& node.children_count == 1 {
			if node.value == '__v3_comptime_zero' {
				marker_count++
			} else {
				new_marker_count++
			}
			target := ast.child_node(&node, 0)
			if target.kind == .array_init && target.value_text() == '__v3_comptime_type_array' {
				saw_array_target = true
				if target.children_count == 1 {
					elem := ast.child_node(target, 0)
					if elem.kind == .selector && elem.value_text() == 'payload_type' {
						saw_accessor_array_target = true
					}
					if elem.kind == .array_init && elem.value_text() == '__v3_comptime_type_array' {
						saw_nested_array_target = true
						assert elem.children_count == 1
						leaf := ast.child_node(elem, 0)
						assert leaf.kind == .ident
						assert leaf.value_text() == 'int'
					}
					if elem.kind == .ident && elem.value_text() == '?int' {
						saw_optional_array_target = true
					}
					if elem.kind == .ident && elem.value_text() == 'Box[int]' {
						saw_generic_array_target = true
					}
					if elem.kind == .ident && elem.value_text() == 'Box[string]'
						&& node.value == '__v3_comptime_new' {
						saw_generic_new_array_target = true
					}
				}
			}
		}
	}
	assert saw_fn
	assert marker_count == 5
	assert new_marker_count == 1
	assert saw_array_target
	assert saw_accessor_array_target
	assert saw_nested_array_target
	assert saw_optional_array_target
	assert saw_generic_array_target
	assert saw_generic_new_array_target
}

fn test_comptime_fixed_array_targets_stay_type_nodes() {
	ast, _ := parse_span_source('comptime_fixed_array_type_arg', 'struct Box[T] {}

fn main() {
	_ := \$zero([2]int{})
	_ := \$new([3]Box[int]{})
}
')
	mut saw_zero := false
	mut saw_new := false
	for node in ast.nodes {
		if node.kind != .string_literal || node.children_count != 1 {
			continue
		}
		target := ast.child_node(&node, 0)
		if node.value == '__v3_comptime_zero' && target.kind == .ident && target.value_text() == '[2]int' {
			saw_zero = true
		}
		if node.value == '__v3_comptime_new' && target.kind == .ident
			&& target.value_text() == '[3]Box[int]' {
			saw_new = true
		}
	}
	assert saw_zero
	assert saw_new
}

fn test_comptime_map_and_generic_targets_stay_type_nodes() {
	ast, _ := parse_span_source('comptime_map_generic_type_arg', 'struct Box[T] {}

fn main() {
	_ := \$zero(map[string]int{})
	_ := \$new(Box[int]{})
}
')
	mut saw_map := false
	mut saw_generic := false
	mut saw_main := false
	for node in ast.nodes {
		if node.kind == .fn_decl && node.value == 'main' {
			saw_main = true
			assert node.children_count == 2
			assert ast.child_node(&node, 0).kind == .decl_assign
			assert ast.child_node(&node, 1).kind == .decl_assign
		}
		if node.kind != .string_literal || node.children_count != 1 {
			continue
		}
		target := ast.child_node(&node, 0)
		if node.value == '__v3_comptime_zero' && target.kind == .ident
			&& target.value_text() == 'map[string]int' {
			saw_map = true
		}
		if node.value == '__v3_comptime_new' && target.kind == .ident && target.value_text() == 'Box[int]' {
			saw_generic = true
		}
	}
	assert saw_main
	assert saw_map
	assert saw_generic
}

// The local-binding scope powers template-closure callee classification: a bare callee is
// captured only when it names an in-scope local binding, never a module/top-level function.
fn test_local_binding_scopes_track_shadowing_and_nesting() {
	mut p := Parser.new(pref.new_preferences())
	assert !p.is_local_binding('render')
	// declare_local_binding is a no-op until a scope is open.
	p.declare_local_binding('render')
	assert !p.is_local_binding('render')

	p.begin_local_binding_scope()
	p.declare_local_binding('render')
	p.declare_local_binding('row')
	assert p.is_local_binding('render')
	assert p.is_local_binding('row')
	// A module/top-level function name is never an in-scope binding.
	assert !p.is_local_binding('helper')
	// `_` and empty names are not bindings.
	p.declare_local_binding('_')
	assert !p.is_local_binding('_')

	// A nested scope's bindings disappear when it closes; the outer binding survives.
	p.begin_local_binding_scope()
	p.declare_local_binding('render')
	p.declare_local_binding('inner')
	assert p.is_local_binding('render')
	assert p.is_local_binding('inner')
	p.end_local_binding_scope()
	assert p.is_local_binding('render')
	assert !p.is_local_binding('inner')

	p.end_local_binding_scope()
	assert !p.is_local_binding('render')
	assert !p.is_local_binding('row')
}

fn test_inline_struct_access_modifiers_preserve_field_metadata() {
	src := 'struct Record {
	private_value int
	mut mutable_value int
	pub public_value int
	pub mut public_mutable_value int
	private_again int
pub:
	section_value int
	mut override_value int
	section_again int
	pub mut left, right int
	mut u8
}
'
	ast := parse_span_text('inline_struct_access.v', src)
	fields := ast.nodes.filter(it.kind == .field_decl)
	assert fields.map(it.value) == ['private_value', 'mutable_value', 'public_value',
		'public_mutable_value', 'private_again', 'section_value', 'override_value', 'section_again',
		'left', 'right', 'mut']
	for i, expected in ['', 'mi', 'pi', 'mpi', '', 'p', 'mi', 'p', 'mpi', 'mpi', 'p'] {
		meta := fields[i].generic_params()
		assert (if meta.len > 0 { meta[0] } else { '' }) == expected, fields[i].value
		assert src[fields[i].pos.offset..].starts_with(fields[i].value)
	}
}

fn test_struct_access_keyword_fields_keep_composite_types() {
	ast := parse_span_text('access_keyword_types.v', 'struct ArrayField { pub []int }
struct MapField { pub map[string]int }
struct PointerField { pub &int = unsafe { nil } }
struct FunctionField { pub fn () int }
struct GenericField { pub Box[int] }
struct QualifiedField { pub other.Value }
struct MutableArrayField { mut []int }
struct ChannelField { pub chan int }
struct ThreadField { pub thread int }
struct InlineComposite {
	pub items []int
	pub values [3]int
}
')
	fields := ast.nodes.filter(it.kind == .field_decl)
	assert fields.map(it.value) == ['pub', 'pub', 'pub', 'pub', 'pub', 'pub', 'mut', 'pub', 'pub',
		'items', 'values']
	assert fields.map(it.typ_text()) == ['[]int', 'map[string]int', '&int', 'fn() int', 'Box[int]',
		'other.Value', '[]int', 'chan int', 'thread int', '[]int', '[3]int']
	for field in fields[..9] {
		assert field.generic_params().len == 0 || field.generic_params()[0] == ''
	}
	assert fields[9].generic_params()[0] == 'pi'
	assert fields[10].generic_params()[0] == 'pi'
}

fn test_inline_struct_access_preserves_attributes_after_modifier() {
	ast := parse_span_text('inline_access_attributes.v', 'struct Record {
	pub @[required] value int
	pub mut @[required] other int
}
')
	fields := ast.nodes.filter(it.kind == .field_decl)
	assert fields.map(it.value) == ['value', 'other']
	assert fields[0].generic_params() == ['pi', 'required']
	assert fields[1].generic_params() == ['mpi', 'required']
}
