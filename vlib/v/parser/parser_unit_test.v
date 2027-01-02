module parser

import v.flat
import v.pref

const unit_test_file_name = 'parser_unit_test.v'

fn parse_unit_source(source string) &flat.FlatAst {
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_text(unit_test_file_name, source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	return a
}

fn parse_unit_source_fmt(source string) &flat.FlatAst {
	mut prefs := pref.new_preferences()
	prefs.is_fmt = true
	mut p := Parser.new(prefs)
	a := p.parse_text(unit_test_file_name, source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	return a
}

fn parse_unit_errors(source string) []Diagnostic {
	mut p := Parser.new(pref.new_preferences())
	p.parse_text(unit_test_file_name, source)
	assert p.diagnostics.len > 0, 'expected a diagnostic for: ${source}'
	return p.diagnostics
}

fn unit_nodes(a &flat.FlatAst, kind flat.NodeKind) []flat.Node {
	return a.nodes.filter(it.kind == kind)
}

fn unit_node(a &flat.FlatAst, kind flat.NodeKind) flat.Node {
	nodes := unit_nodes(a, kind)
	assert nodes.len == 1, 'expected exactly one ${kind} node, got ${nodes.len}'
	return nodes[0]
}

fn unit_param_types(source string) []string {
	a := parse_unit_source(source)
	mut types := []string{}
	for param in unit_nodes(a, .param) {
		types << param.typ_text()
	}
	return types
}

fn unit_op_symbol(op flat.Op) string {
	return match op {
		.plus { '+' }
		.minus { '-' }
		.mul { '*' }
		.div { '/' }
		.mod { '%' }
		.eq { '==' }
		.ne { '!=' }
		.lt { '<' }
		.gt { '>' }
		.le { '<=' }
		.ge { '>=' }
		.amp { '&' }
		.pipe { '|' }
		.xor { '^' }
		.left_shift { '<<' }
		.right_shift { '>>' }
		.logical_and { '&&' }
		.logical_or { '||' }
		.not { '!' }
		.bit_not { '~' }
		.arrow { '<-' }
		else { '${op}' }
	}
}

fn unit_expr_text(a &flat.FlatAst, id flat.NodeId) string {
	n := a.node(id)
	match n.kind {
		.ident, .int_literal, .float_literal, .bool_literal, .string_literal, .char_literal {
			return n.value
		}
		.paren {
			return 'paren(${unit_expr_text(a, a.child(n, 0))})'
		}
		.prefix {
			return '${unit_op_symbol(n.op)}${unit_expr_text(a, a.child(n, 0))}'
		}
		.postfix {
			suffix := match n.op {
				.inc { '++' }
				.dec { '--' }
				else { '${n.op}' }
			}
			return '${unit_expr_text(a, a.child(n, 0))}${suffix}'
		}
		.infix {
			left := unit_expr_text(a, a.child(n, 0))
			right := unit_expr_text(a, a.child(n, 1))
			return '(${left} ${unit_op_symbol(n.op)} ${right})'
		}
		.call {
			mut args := []string{}
			for i in 1 .. n.children_count {
				args << unit_expr_text(a, a.child(n, i))
			}
			return '${unit_expr_text(a, a.child(n, 0))}(${args.join(', ')})'
		}
		.selector {
			return '${unit_expr_text(a, a.child(n, 0))}.${n.value}'
		}
		.index {
			return '${unit_expr_text(a, a.child(n, 0))}[${unit_expr_text(a, a.child(n, 1))}]'
		}
		.or_expr {
			return '${unit_expr_text(a, a.child(n, 0))}${n.value}'
		}
		else {
			return '${n.kind}'
		}
	}
}

// unit_expr parses `_ := expr` inside a function body and renders the expression tree.
fn unit_expr(expr string) string {
	a := parse_unit_source('fn main() {\n\t_ := ${expr}\n}')
	assign := unit_node(a, .decl_assign)
	return unit_expr_text(a, a.child(&assign, 1))
}

fn test_infix_operator_precedence() {
	assert unit_expr('1 + 2 * 3') == '(1 + (2 * 3))'
	assert unit_expr('1 * 2 + 3') == '((1 * 2) + 3)'
	assert unit_expr('1 << 2 + 3') == '((1 << 2) + 3)'
	assert unit_expr('a || b && c') == '(a || (b && c))'
	assert unit_expr('a == b && c != d') == '((a == b) && (c != d))'
	assert unit_expr('1 < 2 == true') == '((1 < 2) == true)'
	assert unit_expr('a % b * c') == '((a % b) * c)'
	assert unit_expr('a + b - c') == '((a + b) - c)'
	assert unit_expr('1 - 2 - 3') == '((1 - 2) - 3)'
}

fn test_parentheses_override_precedence() {
	assert unit_expr('(1 + 2) * 3') == '(paren((1 + 2)) * 3)'
	assert unit_expr('a && (b || c)') == '(a && paren((b || c)))'
}

fn test_prefix_and_postfix_binding() {
	assert unit_expr('-a * b') == '(-a * b)'
	assert unit_expr('!a || b') == '(!a || b)'
	assert unit_expr('~x & y') == '(~x & y)'
	assert unit_expr('- -x') == '--x'
	assert unit_expr('*p + 1') == '(*p + 1)'
	assert unit_expr('a++') == 'a++'
	assert unit_expr('a--') == 'a--'
	assert unit_expr('&a.b') == '&a.b'
}

fn test_postfix_chains_keep_left_to_right_order() {
	assert unit_expr('a.b.c') == 'a.b.c'
	assert unit_expr('a[0].b') == 'a[0].b'
	assert unit_expr('f(1)(2)') == 'f(1)(2)'
	a := parse_unit_source('fn main() {\n\t_ := a.b().c[0]!\n}')
	assign := unit_node(a, .decl_assign)
	outer := a.node(a.child(&assign, 1))
	assert outer.kind == .or_expr
	assert outer.value == '!'
	assert a.node(a.child(outer, 0)).kind == .index
	assert a.node(a.child(outer, 1)).kind == .empty
}

fn test_option_and_result_postfix_operators() {
	a := parse_unit_source('fn main() {\n\t_ := x?\n\t_ := y!\n\t_ := z or { 0 }\n}')
	ors := unit_nodes(a, .or_expr)
	assert ors.len == 3
	assert ors[0].value == '?'
	assert ors[1].value == '!'
	assert ors[2].value == ''
	assert a.node(a.child(&ors[2], 1)).kind == .block
}

fn test_channel_receive_and_send_expressions() {
	a := parse_unit_source('fn main() {\n\tx := <-ch\n\tch <- 1\n}')
	recv := unit_node(a, .decl_assign)
	assert a.child_node(&recv, 1).kind == .prefix
	assert a.child_node(&recv, 1).op == .arrow
	send := unit_nodes(a, .infix).filter(it.op == .arrow)
	assert send.len == 1
	assert a.child_node(&send[0], 0).value == 'ch'
}

fn test_map_and_array_init_expressions() {
	a := parse_unit_source('fn main() {\n\tm := map[string]int{}\n\tarr := []int{}\n\tsolid := [1, 2]!\n}')
	assert unit_nodes(a, .map_init).len == 1
	assert unit_nodes(a, .array_init).len == 1
	literals := unit_nodes(a, .array_literal)
	assert literals.len == 1
	assert literals[0].children_count == 2
}

fn test_fn_literal_and_lambda_expressions() {
	a := parse_unit_source('fn main() {\n\tf := fn (y int) int { return y }\n\tg := |z| z + 1\n}')
	assert unit_nodes(a, .fn_literal).len == 1
	assert unit_nodes(a, .param).len == 1
	lambdas := unit_nodes(a, .lambda_expr)
	assert lambdas.len == 1
	assert lambdas[0].children_count == 2
}

fn test_no_arg_lambda_expression() {
	a := parse_unit_source('fn main() {\n\tf := || 42\n}')
	lambda := unit_node(a, .lambda_expr)
	assert lambda.children_count == 1
	assert a.child_node(&lambda, 0).kind == .int_literal
}

fn test_comptime_fn_call_expression() {
	a := parse_unit_source('fn main() {\n\tx := $foo(1)\n}')
	paren := unit_node(a, .paren)
	assert paren.value == '__v_comptime'
	assert paren.children_count == 1
}

fn test_spawn_and_go_expressions() {
	a := parse_unit_source('fn main() {\n\tspawn f()\n\tgo g()\n}')
	spawns := unit_nodes(a, .spawn_expr)
	assert spawns.len == 2
	assert spawns[0].value == 'spawn'
	assert spawns[1].value == 'go'
}

fn test_assert_statement() {
	a := parse_unit_source('fn main() {\n\tassert x > 0\n}')
	stmt := unit_node(a, .assert_stmt)
	assert stmt.children_count == 1
	assert a.child_node(&stmt, 0).kind == .infix
}

fn test_pseudo_variables_expand_to_literals() {
	a := parse_unit_source('fn main() {\n\t_ := @FILE\n\t_ := @LINE\n\t_ := @MOD\n\t_ := @FN\n}')
	literals := unit_nodes(a, .string_literal)
	assert literals.len == 4
	assert literals[0].value.ends_with('parser_unit_test.v')
	assert literals[1].value.int() > 0
	assert literals[2].value == 'main'
	assert literals[3].value == 'main'
}

fn test_comptime_if_expression() {
	a := parse_unit_source('fn main() {\n\tx := $if threads { 1 } $else { 2 }\n}')
	assign := unit_node(a, .decl_assign)
	assert a.child_node(&assign, 1).kind == .comptime_if
}

fn test_selected_comptime_if_expression_without_else() {
	a := parse_unit_source('fn main() {\n\tx := $if true { 1 }\n}')
	assign := unit_node(a, .decl_assign)
	assert a.child_node(&assign, 1).kind == .int_literal
}

fn test_comptime_match_expression_missing_value_diagnostics() {
	cases := [
		"fn main() {\n\tx := \$match @OS {\n\t\t'nope' { 1 }\n\t}\n\tprintln(x)\n}",
		'fn main() {\n\tx := \$match @OS {}\n\tprintln(x)\n}',
		'fn main() {\n\tx := \$match @OS {\n\t\t@OS {}\n\t}\n\tprintln(x)\n}',
		'fn main() {\n\tx := \$match @OS {\n\t\t\$else {}\n\t}\n\tprintln(x)\n}',
		'fn main() {\n\tx := \$match unknown_subj {}\n\tprintln(x)\n}',
	]
	for src in cases {
		mut p := Parser.new(pref.new_preferences())
		p.parse_text('parser_unit_test.v', src)
		assert p.diagnostics.any(it.message == '`\$match` expression needs a value in the selected branch or an `\$else` fallback'), '${src}\n${p.diagnostics}'
		assign := unit_node(p.a, .decl_assign)
		assert p.a.child_node(&assign, 1).kind == .empty
	}
}

fn test_comptime_match_stmt_without_match_and_expr_with_else() {
	for src in [
		'fn main() {\n\t\$match @OS {}\n}',
		"fn main() {\n\t\$match @OS {\n\t\t'nope' { println(1) }\n\t}\n}",
	] {
		mut p := Parser.new(pref.new_preferences())
		p.parse_text('parser_unit_test.v', src)
		assert !p.diagnostics.any(it.severity == 'error:'), '${src}\n${p.diagnostics}'
	}
	a := parse_unit_source('fn main() {\n\tx := \$match @OS {\n\t\t\$else { 1 }\n\t}\n\tprintln(x)\n}')
	assign := unit_node(a, .decl_assign)
	assert a.child_node(&assign, 1).kind == .int_literal
}

fn test_for_post_multi_assignment() {
	a := parse_unit_source('fn main() {\n\tfor i, j := 0, 0; i < 3; i, j = i + 1, j + 1 { }\n}')
	loop := unit_node(a, .for_stmt)
	assert loop.value == 'c_style'
	assert loop.children_count == 3
	post := a.child_node(&loop, 2)
	assert post.kind == .assign
	assert post.children_count == 4
	assert a.child_node(post, 0).value == 'i'
}

fn test_volatile_declaration() {
	a := parse_unit_source('fn main() {\n\tvolatile x := 1\n\tmut volatile y := 2\n}')
	assigns := unit_nodes(a, .decl_assign)
	assert assigns.len == 2
	assert assigns[0].value == 'volatile'
	assert assigns[1].value == 'volatile'
	assert a.child_node(&assigns[0], 0).value == 'x'
	assert a.child_node(&assigns[1], 0).value == 'y'
}

fn test_generic_receiver_type_cast_diagnostic() {
	diags := parse_unit_errors('fn (r Foo[T]) m() {\n\tx := T()\n}')
	assert diags[0].message.contains('is missing its argument')
}

fn test_unicode_escape_in_string_literal() {
	a := parse_unit_source("fn main() {\n\t_ := '\\u00e9'\n}")
	literal := unit_node(a, .string_literal)
	assert literal.value.bytes() == [u8(0xc3), u8(0xa9)]
}

fn test_assignment_operators_parse_distinct_ops() {
	a := parse_unit_source('fn main() {\n\tmut x := 0\n\tx += 1\n\tx -= 2\n\tx *= 3\n\tx /= 4\n\tx %= 5\n\tx &= 6\n\tx |= 7\n\tx ^= 8\n\tx <<= 9\n\tx >>= 10\n}')
	assigns := unit_nodes(a, .assign)
	expected := [flat.Op.plus_assign, .minus_assign, .mul_assign, .div_assign, .mod_assign,
		.amp_assign, .pipe_assign, .xor_assign, .left_shift_assign, .right_shift_assign]
	mut ops := []flat.Op{}
	for n in assigns {
		ops << n.op
	}
	assert ops == expected
}

fn test_parse_container_and_reference_types() {
	cases := {
		'[]int':               '[]int'
		'[3]int':              '[3]int'
		'map[string]int':      'map[string]int'
		'?int':                '?int'
		'!int':                '!int'
		'&Foo':                '&Foo'
		'&&Foo':               '&&Foo'
		'[]?int':              '[]?int'
		'?[]int':              '?[]int'
		'map[string][]int':    'map[string][]int'
		'?fn (int)':           '?fn(int)'
		'[2][3]int':           '[2][3]int'
		'[]map[string]?[]int': '[]map[string]?[]int'
		'chan int':            'chan int'
	}
	for source, expected in cases {
		assert unit_param_types('fn f(a ${source}) {}') == [expected], source
	}
}

fn test_parse_fn_type_signatures() {
	assert unit_param_types('fn f(g fn (int) string) {}') == ['fn(int) string']
	assert unit_param_types('fn f(g fn ()) {}') == ['fn()']
	assert unit_param_types('fn f(g fn (int, ...string)) {}') == ['fn(int, ...string)']
	assert unit_param_types('fn f(g ?fn (int, int) bool) {}') == ['?fn(int, int) bool']
}

fn test_parse_generic_type_instantiations() {
	assert unit_param_types('fn f(a Foo[int]) {}') == ['Foo[int]']
	assert unit_param_types('fn f(a Foo[int, string]) {}') == ['Foo[int, string]']
	assert unit_param_types('fn f(a map[string]Box[int]) {}') == ['map[string]Box[int]']
	assert unit_param_types('fn f(a []Foo[?int]) {}') == ['[]Foo[?int]']
}

fn test_parse_option_and_result_return_types() {
	a := parse_unit_source('fn f() ?int {\n\treturn none\n}\nfn g() !int {\n\treturn 1\n}\nfn h() ?[]int {\n\treturn none\n}')
	fns := unit_nodes(a, .fn_decl)
	assert fns.len == 3
	assert fns[0].typ_text() == '?int'
	assert fns[1].typ_text() == '!int'
	assert fns[2].typ_text() == '?[]int'
	assert unit_nodes(a, .none_expr).len == 2
}

fn test_parse_named_sum_type() {
	a := parse_unit_source('type Sum = int | string')
	decl := unit_node(a, .type_decl)
	assert decl.value == 'Sum'
	assert decl.children_count == 2
	assert a.child_node(&decl, 0).value_text() == 'int'
	assert a.child_node(&decl, 1).value_text() == 'string'
}

fn test_parse_type_aliases() {
	cases := {
		'type Alias = []int':             '[]int'
		'type Fn = fn (int) string':      'fn(int) string'
		'type MapAlias = map[string]int': 'map[string]int'
		'type Opt = ?int':                '?int'
	}
	for source, expected in cases {
		decl := unit_node(parse_unit_source(source), .type_decl)
		assert decl.typ_text() == expected, source
	}
}

fn test_array_literal_assignment_target() {
	for target in ["['a']", '[1, 2]', '[]int{}'] {
		diags := parse_unit_errors('fn main() { ${target} = [1] }')
		assert diags.len == 1
		assert diags[0].message == 'cannot assign to an array literal'
	}
	parse_unit_source('fn main() { mut a := [1]\n a = [2]\n a[0] = 3 }')
}

fn test_duplicate_fixed_array_marker() {
	for expr in ['[1, 2]! !', '[1, 2]!!', '[1]! !'] {
		diags := parse_unit_errors('fn main() { println(a == ${expr}) }')
		assert diags[0].message == 'unexpected `!` after fixed array literal'
	}
	parse_unit_source('fn main() { a := [1, 2]!\n println(a != [1, 2]!)\n println(a[0]!) }')
}

fn test_parse_fixed_array_type_keeps_size_expression() {
	a := parse_unit_source('fn f(a [3]int) {}')
	param := unit_node(a, .param)
	assert param.typ_text() == '[3]int'
	size := unit_node(a, .int_literal)
	assert size.value == '3'
}

fn test_if_else_chain_nests_else_if() {
	a := parse_unit_source('fn main() {\n\tif x { } else if y { } else { }\n}')
	ifs := unit_nodes(a, .if_expr)
	assert ifs.len == 2
	outer := ifs[1]
	assert outer.children_count == 3
	assert a.child_node(&outer, 0).kind == .ident
	assert a.child_node(&outer, 0).value == 'x'
	assert a.child_node(&outer, 1).kind == .block
	assert a.child_node(&outer, 2).kind == .if_expr
	inner := a.child_node(&outer, 2)
	assert a.child_node(inner, 0).value == 'y'
	assert a.child_node(inner, 2).kind == .block
}

fn test_if_guard_binding_and_else() {
	a := parse_unit_source('fn main() {\n\tif x := f() { }\n\tif y := g() { } else { }\n}')
	ifs := unit_nodes(a, .if_expr)
	assert ifs.len == 2
	assert ifs[0].children_count == 2
	guard := a.child_node(&ifs[0], 0)
	assert guard.kind == .decl_assign
	assert a.child_node(guard, 0).value == 'x'
	assert a.child_node(guard, 1).kind == .call
	assert ifs[1].children_count == 3
	assert a.child_node(&ifs[1], 0).kind == .decl_assign
	assert a.child_node(&ifs[1], 2).kind == .block
}

fn test_match_patterns_ranges_and_else() {
	a := parse_unit_source('fn main() {\n\tmatch y {\n\t\t1, 2 { }\n\t\t3...5 { }\n\t\telse { }\n\t}\n}')
	branches := unit_nodes(a, .match_branch)
	assert branches.len == 3
	assert branches[0].value == '2'
	assert branches[1].value == '1'
	assert branches[2].value == 'else'
	ranges := unit_nodes(a, .range)
	assert ranges.len == 1
	assert ranges[0].children_count == 2
}

fn test_match_type_branches() {
	a := parse_unit_source('fn main() {\n\tmatch y {\n\t\tint { }\n\t\tstring { }\n\t\telse { }\n\t}\n}')
	branches := unit_nodes(a, .match_branch)
	assert branches.len == 3
	assert a.child_node(&branches[0], 0).value_text() == 'int'
	assert a.child_node(&branches[1], 0).value_text() == 'string'
	assert unit_nodes(a, .match_stmt).len == 1
}

fn test_c_style_for_loop_headers() {
	a := parse_unit_source('fn main() {\n\tfor i := 0; i < 3; i++ { }\n\tfor j := 0; ; j++ { }\n\tfor ; k < 3; { }\n}')
	loops := unit_nodes(a, .for_stmt)
	assert loops.len == 3
	assert loops.all(it.value == 'c_style')
	assert loops[0].children_count == 3
	assert a.child_node(&loops[0], 0).kind == .decl_assign
	assert a.child_node(&loops[0], 1).kind == .infix
	assert a.child_node(&loops[0], 2).kind == .expr_stmt
	assert a.child_node(&loops[1], 1).kind == .empty
	assert a.child_node(&loops[2], 0).kind == .empty
	assert a.child_node(&loops[2], 2).kind == .empty
}

fn test_for_in_bindings_and_mutability() {
	a := parse_unit_source('fn main() {\n\tfor v in xs { }\n\tfor i, v in xs { }\n\tfor mut w in xs { }\n\tfor j, mut u in xs { }\n\tfor k, val in m { }\n}')
	loops := unit_nodes(a, .for_in_stmt)
	assert loops.len == 5
	assert loops.all(it.children_count == 3)
	assert loops.all(it.value == '3')
	assert a.child(&loops[0], 1) == flat.empty_node
	assert a.node(a.child(&loops[0], 2)).kind == .ident
	assert a.node(a.child(&loops[1], 0)).value == 'i'
	assert a.node(a.child(&loops[1], 1)).value == 'v'
	assert loops[2].op == .amp
	assert loops[3].op == .amp
}

fn test_for_in_range_and_infinite_loop() {
	a := parse_unit_source('fn main() {\n\tfor i in 0 .. 10 { }\n\tfor { }\n}')
	loops := unit_nodes(a, .for_in_stmt)
	assert loops.len == 1
	assert a.child_node(&loops[0], 0).value == 'i'
	assert a.child_node(&loops[0], 2).kind == .range
	infinite := unit_nodes(a, .for_stmt)
	assert infinite.len == 1
	assert infinite[0].children_count == 3
	assert a.node(a.child(&infinite[0], 0)).kind == .empty
}

fn test_select_receive_send_and_timeout_branches() {
	a := parse_unit_source('fn main() {\n\tselect {\n\t\ta := <-ch { }\n\t\tch <- 1 { }\n\t\t2 * time.second { }\n\t}\n}')
	branches := unit_nodes(a, .select_branch)
	assert branches.len == 3
	assert branches[0].value == 'recv'
	assert a.child_node(&branches[0], 1).kind == .prefix
	assert a.child_node(&branches[0], 1).op == .arrow
	assert branches[1].value == ''
	assert a.child_node(&branches[1], 0).kind == .infix
	assert a.child_node(&branches[1], 0).op == .arrow
	assert a.child_node(&branches[2], 0).kind == .infix
	assert a.child_node(&branches[2], 0).op == .mul
}

fn test_select_else_branch() {
	a := parse_unit_source('fn main() {\n\tselect {\n\t\ta := <-ch { }\n\t\telse { }\n\t}\n}')
	branches := unit_nodes(a, .select_branch)
	assert branches.len == 2
	assert branches[1].value == 'else'
	assert branches[1].children_count == 0
}

fn test_select_mut_receive_binding() {
	a := parse_unit_source('fn main() {\n\tselect {\n\t\tmut a := <-ch { }\n\t\t_ := <-done { }\n\t}\n}')
	branches := unit_nodes(a, .select_branch)
	assert branches.len == 2
	assert branches.all(it.value == 'recv')
	assert a.child_node(&branches[0], 0).value == 'a'
	assert a.child_node(&branches[1], 0).value == '_'
}

fn test_defer_block_and_rejected_defer_call() {
	a := parse_unit_source('fn main() {\n\tdefer {\n\t\tf()\n\t}\n}')
	stmt := unit_node(a, .defer_stmt)
	assert stmt.children_count == 1
	assert a.child_node(&stmt, 0).kind == .block
	diags := parse_unit_errors('fn main() {\n\tdefer f()\n}')
	assert diags.any(it.message.contains('unexpected eof'))
}

fn test_unsafe_block_as_statement_and_expression() {
	a := parse_unit_source('fn main() {\n\tunsafe { p = nil }\n\tx := unsafe { y }\n}')
	blocks := unit_nodes(a, .block).filter(it.value == 'unsafe')
	assert blocks.len == 2
	assert a.child_node(&blocks[0], 0).kind == .assign
	assign := unit_nodes(a, .decl_assign)
	assert assign.len == 1
	assert a.child_node(&assign[0], 1).kind == .block
}

fn test_lock_and_rlock_blocks() {
	a := parse_unit_source('fn main() {\n\tlock m { m.x++ }\n\trlock n { _ := n.x }\n\tlock a, b { }\n}')
	locks := unit_nodes(a, .lock_expr)
	assert locks.len == 3
	assert locks[0].value == 'lock'
	assert locks[1].value == 'rlock'
	assert locks[0].children_count == 2
	assert locks[2].children_count == 3
	assert a.child_node(&locks[0], 1).kind == .block
	assert a.child_node(&locks[2], 2).kind == .block
}

fn test_goto_and_labels() {
	a := parse_unit_source('fn main() {\n\tgoto done\n\tdone:\n}')
	assert unit_node(a, .goto_stmt).value == 'done'
	assert unit_node(a, .label_stmt).value == 'done'
}

fn test_compile_time_message_statements() {
	a := parse_unit_source("fn main() {\n\t$compile_error('boom')\n\t$compile_warn('careful')\n\t$compile_notice('note')\n}")
	calls := unit_nodes(a, .call)
	values := calls.map(it.value)
	assert values == ['__v_compile_error', '__v_compile_warn', '__v_compile_notice']
}

fn test_static_declaration_and_debugger_statement() {
	a := parse_unit_source('fn main() {\n\tstatic x := 1\n\t$dbg\n}')
	assign := unit_node(a, .decl_assign)
	assert assign.value == 'static'
	assert a.child_node(&assign, 0).value == 'x'
	assert unit_nodes(a, .debugger_stmt).len == 1
}

fn test_labeled_break_and_continue() {
	a := parse_unit_source('fn main() {\n\touter: for {\n\t\tbreak outer\n\t}\n\tinner: for {\n\t\tcontinue inner\n\t}\n}')
	breaks := unit_nodes(a, .break_stmt)
	continues := unit_nodes(a, .continue_stmt)
	assert breaks.len == 1
	assert breaks[0].value == 'outer'
	assert continues.len == 1
	assert continues[0].value == 'inner'
	labels := unit_nodes(a, .label_stmt)
	assert labels.len == 2
	fors := unit_nodes(a, .for_stmt)
	assert fors[0].children_count == 4
	mut has_break := false
	for id in a.children_of(&fors[0]) {
		node := a.node(id)
		has_break = has_break || node.kind == .break_stmt
	}
	assert has_break
}

fn test_bare_at_struct_field() {
	for source in ['struct Aa {\n@:\n x int\n}', 'struct Aa { x, @ int }'] {
		diags := parse_unit_errors(source)
		assert diags[0].message == 'invalid field name'
	}
	parse_unit_source('struct Aa { @type int\n @[required] value int }')
}

fn test_struct_field_sections_and_embedding() {
	a := parse_unit_source('struct Foo {\n\ta int\nmut:\n\tb string\npub mut:\n\tc bool\n__global:\n\td u8\n}\nstruct Bar {\n\tFoo\n\te f64 = 1.5\n}')
	fields := unit_nodes(a, .field_decl)
	assert fields.len == 6
	assert fields[0].value == 'a'
	assert fields[0].typ_text() == 'int'
	assert fields[1].typ_text() == 'string'
	assert fields[2].typ_text() == 'bool'
	assert fields[3].typ_text() == 'u8'
	assert fields[4].value == 'Foo'
	assert fields[4].typ_text() == 'Foo'
	assert fields[5].children_count == 1
	assert a.child_node(&fields[5], 0).kind == .float_literal
	structs := unit_nodes(a, .struct_decl)
	assert structs.len == 2
}

fn test_struct_generic_and_public_flags() {
	a := parse_unit_source('pub struct Box[T] {\n\tvalue T\n}')
	decl := unit_node(a, .struct_decl)
	assert decl.value == 'Box'
	assert decl.op == .arrow
	assert decl.typ_text() == 'generic'
	field := unit_node(a, .field_decl)
	assert field.typ_text() == 'T'
}

fn test_numeric_enum_field_names() {
	diags := parse_unit_errors('enum Ab {\n 1\n 2\n}')
	assert diags.len == 2
	assert diags.all(it.message == 'invalid enum field name')
	parse_unit_source('enum Ab { one = 1\n two = 2 }')
}

fn test_enum_fields_values_backing_type_and_attrs() {
	a := parse_unit_source('@[flag]\nenum Color as u8 {\n\tred = 3\n\tgreen\n}')
	decl := unit_node(a, .enum_decl)
	assert decl.value == 'Color'
	assert decl.typ_text() == 'flag'
	assert flat.source_type_name(decl.payload_ptr().enum_backing_type) == 'u8'
	fields := unit_nodes(a, .enum_field)
	assert fields.len == 2
	assert fields[0].value == 'red'
	assert fields[0].children_count == 1
	assert a.child_node(&fields[0], 0).value == '3'
	assert fields[1].value == 'green'
	assert fields[1].children_count == 0
}

fn test_numeric_interface_member() {
	diags := parse_unit_errors('interface Ii {\n 3\n}')
	assert diags.len == 1
	assert diags[0].message == 'invalid interface member name'
	parse_unit_source('interface Ii { io.Reader\n read_bytes() [3]u8 }')
}

fn test_interface_methods() {
	a := parse_unit_source('interface Bar {\n\tbaz() int\nmut:\n\tqux(s string) ?bool\n}')
	fields := unit_nodes(a, .interface_field)
	assert fields.len == 2
	assert fields[0].value == 'baz'
	assert fields[0].typ_text() == 'int'
	assert fields[0].op == .dot
	assert fields[1].value == 'qux'
	assert fields[1].typ_text() == '?bool'
}

fn test_const_block_and_field_values() {
	a := parse_unit_source("const (\n\ta = 1\n\tb = 'two'\n)")
	decl := unit_node(a, .const_decl)
	assert decl.children_count == 2
	fields := unit_nodes(a, .const_field)
	assert fields.len == 2
	assert fields[0].value == 'a'
	assert fields[0].children_count == 1
	assert a.child_node(&fields[0], 0).value == '1'
	assert fields[1].value == 'b'
	assert a.child_node(&fields[1], 0).kind == .string_literal
}

fn test_generic_fn_declaration() {
	a := parse_unit_source('fn id[T](x T) T {\n\treturn x\n}')
	decl := unit_node(a, .fn_decl)
	assert decl.value == 'id'
	assert decl.typ_text() == 'T'
	param := unit_node(a, .param)
	assert param.typ_text() == 'T'
	assert unit_nodes(a, .return_stmt).len == 1
}

fn test_generic_method_receiver() {
	a := parse_unit_source('fn (r Foo[T]) method() {}')
	decl := unit_node(a, .fn_decl)
	assert decl.value == 'Foo[T].method'
	param := unit_node(a, .param)
	assert param.value == 'r'
	assert param.typ_text() == 'Foo[T]'
	assert param.op == .dot
}

fn test_top_level_compile_error_statement() {
	a := parse_unit_source("$compile_error('nope')")
	call := unit_node(a, .call)
	assert call.value == '__v_compile_error'
	assert a.child_node(&call, 1).value == 'nope'
}

fn test_comptime_fn_declaration() {
	a := parse_unit_source('comptime fn f() {}')
	decl := unit_node(a, .fn_decl)
	assert decl.value == 'f'
}

fn test_union_declaration() {
	a := parse_unit_source('union Foo {\n\ta int\n\tb string\n}')
	decl := unit_node(a, .struct_decl)
	assert decl.value == 'Foo'
	fields := unit_nodes(a, .field_decl)
	assert fields.len == 2
	assert fields[0].typ_text() == 'int'
	assert fields[1].typ_text() == 'string'
}

fn test_fn_attributes_become_directives() {
	a := parse_unit_source('@[inline]\nfn f() {}')
	directive := unit_node(a, .directive)
	assert directive.value == '@attributes:1'
	assert unit_nodes(a, .fn_decl).len == 1
	b := parse_unit_source("@[c: 'x']\nfn g() {}")
	assert unit_node(b, .directive).value == '@attributes:1'
	flag := parse_unit_source('@[flag]\nenum Color {\n\ta\n}')
	assert unit_node(flag, .enum_decl).typ_text() == 'flag'
}

fn test_struct_level_attributes() {
	a := parse_unit_source('@[packed]\nstruct Foo {\n\ta int\n}')
	assert unit_nodes(a, .struct_decl).len == 1
	assert unit_nodes(a, .directive).len == 1
	assert unit_nodes(a, .field_decl).len == 1
}

fn test_field_attribute_stays_in_type_text() {
	a := parse_unit_source('struct Foo {\n\ta int [required]\n}')
	field := unit_node(a, .field_decl)
	assert field.typ_text() == 'int[required]'
}

fn test_embedded_field_attributes_are_rejected() {
	diags := parse_unit_errors('struct Foo {\n\tBar [required]\n}')
	assert diags[0].message == 'cannot use attributes on embedded structs'
	assert diags[0].line == 2
}

fn test_statement_attributes_are_skipped() {
	a := parse_unit_source('fn main() {\n\t@[inline]\n\tx := 1\n}')
	assign := unit_node(a, .decl_assign)
	assert a.child_node(&assign, 0).value == 'x'
}

fn test_comptime_if_selects_declaration_branch() {
	a := parse_unit_source('$if !debug {\n\tfn enabled() {}\n} $else {\n\tfn disabled() {}\n}')
	fns := unit_nodes(a, .fn_decl)
	assert fns.len == 1
	assert fns[0].value == 'enabled'
}

fn test_string_interpolation_children() {
	a := parse_unit_source("fn main() {\n\t_ := 'a \${b} c'\n}")
	interp := unit_node(a, .string_interp)
	assert interp.children_count == 3
	assert a.child_node(&interp, 0).kind == .string_literal
	assert a.child_node(&interp, 0).value == 'a '
	assert a.child_node(&interp, 1).kind == .ident
	assert a.child_node(&interp, 1).value == 'b'
	assert a.child_node(&interp, 2).kind == .string_literal
	assert a.child_node(&interp, 2).value == ' c'
}

fn test_string_interpolation_of_expressions_and_format() {
	a := parse_unit_source("fn main() {\n\t_ := '\${a + b}'\n\t_ := 'x \${y:5}'\n}")
	interps := unit_nodes(a, .string_interp)
	assert interps.len == 2
	assert interps[0].children_count == 1
	assert a.child_node(&interps[0], 0).kind == .infix
	assert interps[1].children_count == 2
	directive := unit_node(a, .directive)
	assert directive.value == 'string_interp_format'
	assert directive.typ_text() == '5'
}

fn test_raw_and_escaped_strings_do_not_interpolate() {
	a := parse_unit_source("fn main() {\n\t_ := r'raw \${x}'\n\t_ := 'escaped \\\${x}'\n}")
	assert unit_nodes(a, .string_interp).len == 0
	literals := unit_nodes(a, .string_literal)
	assert literals.len == 2
	assert literals[0].value == 'raw \${x}'
	assert literals[0].typ_text().starts_with('raw:')
	assert literals[1].value == 'escaped \${x}'
}

fn test_unexpected_token_diagnostics() {
	diags := parse_unit_errors('fn main() {\n\tx := }\n')
	assert diags.len == 1
	assert diags[0].message == 'invalid expression: unexpected token `}`'
	assert diags[0].line == 2
	assert diags[0].column == 7
	more := parse_unit_errors('fn main() {\n\tx := 1 + }\n')
	assert more[0].message == 'invalid expression: unexpected token `}`'
	bracket := parse_unit_errors('fn main() {\n\tx := [1, 2 }\n')
	assert bracket[0].message == 'unexpected token `}`, expecting `]`'
}

fn test_unclosed_construct_diagnostics() {
	cases := {
		'fn f() {':                    'unexpected eof, expecting `}`'
		'struct S {':                  'unexpected eof, expecting `}`'
		'fn main() { if x { }':        'unexpected eof, expecting `}`'
		'fn main() { match x { 1 { }': 'unexpected eof, expecting `}`'
		'fn f(a int':                  'unexpected eof, expecting `)`'
		'fn main() { for {':           'unexpected eof, expecting `}`'
	}
	for source, message in cases {
		diags := parse_unit_errors(source)
		assert diags[0].message == message, source
	}
}

fn test_unclosed_sizeof_in_array_size() {
	for source in ['struct Aa { x [64 - sizeof(u64]u8 }', 'struct Aa { x [sizeof(1]u8 }'] {
		diags := parse_unit_errors(source)
		assert diags.len == 1
		assert diags[0].message == 'expected `)` after `sizeof` argument'
	}
	parse_unit_source('struct Aa { x [64 - sizeof(u64)]u8\n y [sizeof([3]u8)]u8 }')
}

fn test_anonymous_struct_return_requires_function_body() {
	diags := parse_unit_errors('fn f() struct {\n}\nfn main() {}')
	assert diags.len == 1
	assert diags[0].message == 'expected function body after anonymous struct return type'
	parse_unit_source("fn f() struct { x int } { panic('unused') }")
	parse_unit_source('fn C.f() struct { x int }')
	parse_unit_source('comptime fn point() type { return struct { x int } }')
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('module.vh', 'module example\nfn f() struct { x int }')
	assert p.diagnostics.len == 0, p.diagnostics.str()
}

fn test_missing_is_operand_type() {
	for op in ['is', '!is'] {
		diags := parse_unit_errors('fn main() { println(a ${op} ) }')
		assert diags.len == 1
		assert diags[0].message == 'expected type after `${op}`'
		parse_unit_source('fn main() { println(a ${op} int) }')
	}
}

fn test_unclosed_fixed_array_field_type() {
	for source in ['struct Aa { y [nint\n}', 'struct Aa { y [nint }', 'struct Aa { y [n int }'] {
		diags := parse_unit_errors(source)
		assert diags[0].message == 'expected `]` after fixed array size'
	}
	parse_unit_source('struct Aa { x [n]int\n y [(n + 1)]u8\n z [][]int }')
}

fn test_unclosed_parenthesized_field_type() {
	for source in ['struct Aa { x (\n}', 'struct Aa { x (int }', 'struct Aa { x fn () (int, string }'] {
		diags := parse_unit_errors(source)
		assert diags.len == 1
		assert diags[0].message == 'expected `)` after parenthesized type'
	}
	parse_unit_source('struct Aa { Data [(2 + 1) * 2]u8 }')
	parse_unit_source('struct Aa { x ?([]u64)\n cb fn () (int, string) }')
}

fn test_unfinished_string_diagnostic() {
	diags := parse_unit_errors("fn main() {\n\tx := 'unclosed }\n")
	assert diags.any(it.message == 'unfinished string literal')
}

fn test_invalid_map_values_and_match_patterns() {
	for closer in [')', ']'] {
		diags := parse_unit_errors("fn main() { println({'a': ${closer}, 'b': 2}) }")
		assert diags.len == 1
		assert diags[0].message == 'invalid expression: unexpected token `${closer}`'
	}
	for op in ['==', '!=', '<', '<=', '>', '>='] {
		diags := parse_unit_errors('fn main() { match 1 { 0, ${op} {} else {} } }')
		assert diags.len == 1
		assert diags[0].message == 'invalid expression: unexpected token `${op}`'
	}
	parse_unit_source("fn main() { println({'a': int(1), 'b': [2][0]}) }")
	parse_unit_source('fn main() { match true { 1 == 1 {} else {} } }')
	parse_unit_source('fn main() { match 1 { -1, 2 {} else {} } }')
}

fn test_stray_closing_parenthesis_at_statement_start() {
	for source in ['fn main() { ).foo()\n println(1) }', 'fn main() { ) }',
		'fn main() { println(1)\n ).foo() }'] {
		diags := parse_unit_errors(source)
		assert diags.len == 1
		assert diags[0].message == 'invalid expression: unexpected token `)`'
	}
	parse_unit_source('fn main() { println(\n 1\n ) }')
	parse_unit_source('fn main() { x := sizeof(\n u64\n )\n println(x) }')
	parse_unit_source('fn main() { x := typeof(\n 1\n ).name\n println(x) }')
	parse_unit_source('fn main() { x := int(\n 1\n )\n println(x) }')
}

fn test_stray_closing_brace_at_file_scope() {
	diags := parse_unit_errors('}\nfn f() {}\n')
	assert diags.len == 1
	assert diags[0].message == 'invalid expression: unexpected token `}`'
}

fn test_duplicate_mut_struct_section() {
	diags := parse_unit_errors('struct Aa {\nmut mut:\n x int\n}')
	assert diags.len == 1
	assert diags[0].message == 'duplicate `mut` in struct section'
	parse_unit_source('struct Aa { mut mut int }')
	parse_unit_source('struct Aa { pub mut:\n x int }')
}

fn test_module_after_import() {
	for source in ['import os\nmodule main', 'import os\n@[translated]\nmodule main',
		'import os\npub module main'] {
		diags := parse_unit_errors(source)
		assert diags[0].message == 'module declaration must be the first statement'
	}
	parse_unit_source('#!/usr/bin/env -S v run\nmodule main\nimport os')
	parse_unit_source('@[translated]\nmodule main\nimport os')
}

fn test_multi_assignment_with_extra_values() {
	for op in [':=', '='] {
		diags := parse_unit_errors('fn main() { a, b ${op} 1, 2, 3 }')
		assert diags.len == 1
		assert diags[0].message == 'assignment mismatch: 2 variables 3 values'
	}
	parse_unit_source('fn main() { a, b := pair()\n a, b = b, a }')
}

fn test_malformed_module_declarations() {
	diags := parse_unit_errors('module foo.bar\nfn f() {}')
	assert diags[0].message == '`module foo`, unexpected `.` after module name'
	one_line := parse_unit_errors('module main other\nfn f() {}')
	assert one_line[0].message == '`module main`, you can only declare one module, unexpected `other`'
}

fn test_formatter_mode_parses_type_declarations() {
	a := parse_unit_source_fmt('type X = int\ntype Sum = int | string')
	decls := unit_nodes(a, .type_decl)
	assert decls.len == 2
	assert decls[0].value == 'X'
	assert decls[0].typ_text() == 'int'
	assert decls[1].value == 'Sum'
	assert decls[1].children_count == 2
}

fn test_formatter_mode_skips_disabled_enum_comptime_fields() {
	a := parse_unit_source_fmt('enum Color {\n\t$if debug {\n\t\tred\n\t}\n\tgreen\n}')
	fields := unit_nodes(a, .enum_field)
	assert fields.len == 1
	assert fields[0].value == 'green'
}

fn test_formatter_mode_multiline_if_condition() {
	a := parse_unit_source_fmt('fn f() {\n\tif first\n\t\t&& second {\n\t\tx := 1\n\t}\n}')
	iff := unit_node(a, .if_expr)
	assert iff.children_count == 2
	assert a.child_node(&iff, 0).kind == .infix
}

fn test_invalid_for_in_header_diagnostic() {
	diags := parse_unit_errors('fn main() {\n\tfor in xs { }\n}')
	assert diags[0].message == 'invalid expression: unexpected keyword `in`'
}

fn test_unclosed_map_and_select_diagnostics() {
	map_diags := parse_unit_errors('fn main() {\n\tx := map[string] {\n}\n')
	assert map_diags[0].message == 'map value type is missing: use `map[KeyType]ValueType`'
	select_diags := parse_unit_errors('fn main() {\n\tselect {\n')
	assert select_diags[0].message == 'unexpected eof, expecting `}`'
}

fn test_const_without_value_or_type() {
	for source in ['const aa', 'const aa\nfn main() {}', 'const ( aa )'] {
		diags := parse_unit_errors(source)
		assert diags.len == 1
		assert diags[0].message == 'expected a value or type for constant `aa`'
	}
	parse_unit_source('pub const aa int\npub const C.DestroyNotify int')
}

fn test_const_without_value_diagnostic() {
	diags := parse_unit_errors('const x =')
	assert diags[0].message == 'unexpected eof, expecting an expression'
}

fn test_if_and_match_expressions_as_values() {
	a := parse_unit_source('fn main() {\n\tx := if cond { 1 } else { 2 }\n\ty := match n { 0 { 1 } else { 2 } }\n}')
	assigns := unit_nodes(a, .decl_assign)
	assert assigns.len == 2
	assert a.child_node(&assigns[0], 1).kind == .if_expr
	assert a.child_node(&assigns[1], 1).kind == .match_stmt
}

fn test_struct_init_expression() {
	a := parse_unit_source('struct Foo {\n\ta int\n}\nfn main() {\n\tx := Foo{a: 1}\n}')
	init := unit_node(a, .struct_init)
	assert init.value_text() == 'Foo'
	field := unit_node(a, .field_init)
	assert field.value == 'a'
	assert field.children_count == 1
}
