module parser

import v.flat
import v.pref

fn test_function_contracts_preserve_clauses_and_source_positions() {
	source := 'fn maximum(a u32, b u32) u32
requires
    a > 0,
    b > 0
ensures result >= a
    result >= b,
    result == a || result == b
{
    return if a >= b { a } else { b }
}
'
	mut prefs := pref.new_preferences()
	prefs.preserve_fn_contracts = true
	mut p := Parser.new(prefs)
	a := p.parse_text('maximum.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	functions := a.nodes.filter(it.kind == .fn_decl)
	assert functions.len == 1
	children := a.children_of(&functions[0])
	assert children.len == 8
	assert a.node(children[0]).kind == .param
	assert a.node(children[1]).kind == .param
	for i in 2 .. 7 {
		clause := a.node(children[i])
		assert clause.kind == .fn_contract
		assert clause.value == if i < 4 { 'requires' } else { 'ensures' }
		assert clause.children_count == 1
		assert source[clause.pos.offset..clause.pos.end].len > 0
	}
	assert a.node(children[7]).kind == .return_stmt
	assert a.nodes.any(it.kind == .ident && it.value == 'result')
	assert a.nodes.all(it.kind != .defer_result)
}

fn test_function_contract_runtime_lowering_checks_entry_and_deferred_result() {
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_text('lowering.v', 'fn next(value int) int requires value > 0 ensures result > value { return value + 1 }')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	functions := a.nodes.filter(it.kind == .fn_decl)
	children := a.children_of(&functions[0])
	assert children.len == 4
	assert a.node(children[0]).kind == .param
	deferred := a.node(children[1])
	assert deferred.kind == .defer_stmt
	assert deferred.value == flat.fn_contract_runtime_marker
	post_block := a.child_node(deferred, 0)
	assert post_block.kind == .block
	assert post_block.value == flat.fn_contract_runtime_marker
	assert a.child_node(post_block, 0).kind == .assert_stmt
	assert a.node(children[2]).kind == .assert_stmt
	assert a.node(children[3]).kind == .return_stmt
	assert children.all(a.node(it).kind != .fn_contract)
	assert a.nodes.any(it.kind == .defer_result)
}

fn test_function_contracts_accept_scalar_casts_boolean_operators_and_void() {
	for source in [
		'fn f(a u32, b int, ok bool) bool requires ok && a >= u32(0) ensures result == (b > 0) { return b > 0 }',
		'fn f(a int) requires a >= 0 ensures a >= 0 {}',
		'fn f() bool ensures result { return true }',
		'fn f(a int) int\nrequires a > 0\nrequires a < 10\nensures result >= a\n{ return a }',
	] {
		mut p := Parser.new(pref.new_preferences())
		p.parse_text('scalar_contract.v', source)
		assert p.diagnostics.len == 0, '${source}: ${p.diagnostics}'
	}
}

fn test_function_contracts_accept_builtin_value_expressions() {
	for source in [
		'fn first(values []int) int requires values.len > 0 ensures result == values[0] { return values[0] }',
		'fn tail(values []int) []int requires values.len > 0 ensures result == values[1..] { return values[1..] }',
		'fn fixed(values [3]int) [3]int ensures result[..] == values[..] { return values }',
		'fn text(value string) string requires value.len > 0 ensures result[0] == value[0], result[..1] == value[..1] { return value }',
		'fn text(value string) bool ensures result == (value == "hello" + " world") { return value == "hello world" }',
		'fn field(value Item) Item requires value.amount >= 0 ensures result.amount == value.amount { return value }',
		'fn member(value int, values []int) bool ensures result == (value in values), result == (value !in [3, 4]) { return value in values }',
		'fn count(values map[string]int) int ensures result == values.len { return values.len }',
		'fn byte(value u8) u8 ensures result == u8(value) { return value }',
		'fn wide(value i64) i64 ensures result == i64(value) { return value }',
		'fn decimal(value f64) f64 ensures result == value + f64(0.0) { return value }',
		'fn color(value Color) Color ensures result == .red || result == value { return value }',
	] {
		for preserve in [false, true] {
			mut prefs := pref.new_preferences()
			prefs.preserve_fn_contracts = preserve
			mut p := Parser.new(prefs)
			p.parse_text('value_contract.v', source)
			assert p.diagnostics.len == 0, '${source}: ${p.diagnostics}'
		}
	}
}

fn test_function_contract_words_remain_contextual() {
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('contextual.v', 'fn requires(ensures int) int { result := ensures + 1; return result }
fn ensures(requires int) int { return requires }
')
	assert p.diagnostics.len == 0, p.diagnostics.str()
}

fn test_function_contracts_allow_inline_and_verification_attributes() {
	for source in [
		'@[total]\nfn f(value int) int requires value > 0 ensures result == value { return value }',
		'@[never_panics; no_io; no_nan]\nfn f(value int) int ensures result == value { return value }',
		'@[inline]\nfn f(value int) int requires value > 0 ensures result == value { return value }',
		'@[if true]\nfn ordinary() {}\n@[inline]\nfn f(value int) int ensures result == value { return value }',
	] {
		for formatter in [false, true] {
			mut prefs := pref.new_preferences()
			prefs.is_fmt = formatter
			prefs.preserve_fn_contracts = true
			mut p := Parser.new(prefs)
			p.parse_text('inline_contract.v', source)
			assert p.diagnostics.len == 0, '${source}: ${p.diagnostics}'
		}
	}
}

fn test_function_contracts_reject_unsupported_scope_and_source_forms() {
	cases := {
		'fn f(a int) int requires result > 0 { return a }':                                   '`result` is available only'
		'fn f(a int) ensures result > a {}':                                                  '`result` is available only'
		'fn f(result int) int ensures result > 0 { return result }':                          '`result` is reserved'
		'fn f(mut a int) int ensures result > 0 { return a }':                                'named immutable'
		'fn f(a &int) int ensures result > 0 { return 1 }':                                   'named immutable'
		'fn f(a ?int) int ensures result > 0 { return 1 }':                                   'named immutable'
		'fn f(a chan int) int ensures result > 0 { return 1 }':                               'named immutable'
		'fn f(a int = 1) int ensures result > 0 { return a }':                                'default parameter values'
		'fn f[T](a T) int ensures result > 0 { return 1 }':                                   'unsupported on methods'
		'fn (a int) f() int ensures result > 0 { return a }':                                 'unsupported on methods'
		'fn C.f(a int) int ensures result > 0':                                               'unsupported on methods'
		'@[export: "renamed"]\nfn f(a int) int ensures result > 0 { return a }':              'attributed functions'
		'@[if true]\nfn f(a int) int ensures result > 0 { return a }':                        'attributed functions'
		'@[if false]\nfn f(a int) int ensures result > 0 { return a }':                       'attributed functions'
		'@[inline()]\nfn f(a int) int ensures result > 0 { return a }':                       'attributed functions'
		'@["inline"]\nfn f(a int) int ensures result > 0 { return a }':                       'attributed functions'
		'fn f(a int) ?int ensures a > 0 { return a }':                                        'return type'
		'fn f(a int) !int ensures a > 0 { return a }':                                        'return type'
		'fn f(a int) (int, int) ensures a > 0 { return a, a }':                               'return type'
		'fn f(a int) int ensures result > 0 requires a > 0 { return a }':                     'must precede'
		'fn f(a int) int requires { return a }':                                              'requires a boolean expression'
		'fn f(a int) int requires , { return a }':                                            'requires a boolean expression'
		'fn f(a int) int ensures result > 0':                                                 'require a function body'
		'fn f(a int) int ensures result > global_value { return a }':                         'unsupported name'
		'fn f(a int) int ensures helper(a) { return a }':                                     'unsupported name'
		'fn f(a int) int ensures a(a) { return a }':                                          'unsupported expression'
		'fn f(a int) int ensures a++ > 0 { return a }':                                       'pure builtin value expressions'
		'fn f(a int) int ensures &a == &a { return a }':                                      'unsupported expression'
		'fn f(a []int) int ensures a.contains(1) { return 1 }':                               'unsupported expression'
		'fn f(a int) int ensures \$if true { true } \$else { false } { return a }':           'pure builtin value expressions'
		'fn f(a int) int ensures @LINE == @LINE { return a }':                                'compile-time expressions'
		'fn f(a int) int ensures a.@LINE == a.@LINE { return a }':                            'compile-time expressions'
		'fn f(a int) int ensures unsafe { true } { return a }':                               'pure builtin value expressions'
		'fn f(a string) string ensures "\${a}" == a { return a }':                            'pure builtin value expressions'
		'fn f(a string) string ensures "\${\$if true { a } \$else { a }}" == a { return a }': 'pure builtin value expressions'
	}
	for source, message in cases {
		for preserve in [false, true] {
			mut prefs := pref.new_preferences()
			prefs.preserve_fn_contracts = preserve
			mut p := Parser.new(prefs)
			p.parse_text('unsupported_contract.v', source)
			assert p.diagnostics.any(it.message.contains(message)), '${source}: expected ${message}, got ${p.diagnostics}'
		}
	}
}

fn test_function_contracts_reject_unsupported_backends_but_preserve_for_tools() {
	for backend in ['amd64', 'arm64', 'wasm', 'js'] {
		for preserve in [false, true] {
			mut prefs := pref.new_preferences()
			prefs.backend = backend
			prefs.preserve_fn_contracts = preserve
			mut p := Parser.new(prefs)
			p.parse_text('backend_contract.v', 'fn f(a int) int ensures result >= a { return a }')
			assert p.diagnostics.len == if preserve { 0 } else { 1 }, p.diagnostics.str()
		}
	}
}

fn test_function_contract_words_remain_module_qualifiers_in_return_types() {
	for alias in ['requires', 'ensures'] {
		source := 'import time as ${alias}
fn identity(value ${alias}.Time) ${alias}.Time { return value }
'
		for preserve in [false, true] {
			mut prefs := pref.new_preferences()
			prefs.preserve_fn_contracts = preserve
			mut p := Parser.new(prefs)
			a := p.parse_text('qualified_contract_word.v', source)
			assert p.diagnostics.len == 0, '${source}: ${p.diagnostics}'
			functions := a.nodes.filter(it.kind == .fn_decl)
			assert functions.len == 1
			assert functions[0].typ_text() == '${alias}.Time'
			assert a.nodes.all(it.kind != .fn_contract && it.kind != .defer_result)
		}
	}
}

fn test_named_contract_returns_preserve_and_lower_slots() {
	source := 'fn minmax(a u32, b u32) (lo u32, hi u32)
	ensures lo <= hi
	{ if a > b { return b, a }; return a, b }'
	for preserve in [false, true] {
		mut prefs := pref.new_preferences()
		prefs.preserve_fn_contracts = preserve
		mut p := Parser.new(prefs)
		a := p.parse_text('named_returns.v', source)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		function := a.nodes.filter(it.kind == .fn_decl)[0]
		assert function.typ_text() == '(u32, u32)'
		if preserve {
			binding := a.child_node(&function, 2)
			assert binding.kind == .fn_contract && binding.value == 'returns'
			assert a.child_node(binding, 0).value == 'lo'
			assert a.child_node(binding, 1).value == 'hi'
		} else {
			assert a.nodes.any(it.kind == .defer_result && it.value == '0')
			assert a.nodes.any(it.kind == .defer_result && it.value == '1')
		}
	}
}

fn test_named_contract_return_scope_rejections() {
	for source in [
		'fn f(a int) (a int, hi int) ensures hi >= a { return a, a }',
		'fn f() (lo int, lo int) ensures lo >= 0 { return 0, 0 }',
		'fn f() (lo int, hi int) requires lo >= 0 ensures hi >= 0 { return 0, 0 }',
		'fn f() (lo int, hi int) ensures result >= 0 { return 0, 0 }',
		'fn f() (lo int, hi int) { return 0, 0 }',
		'fn f() (lo int, hi string) ensures lo >= 0 { return 0, "" }',
	] {
		mut p := Parser.new(pref.new_preferences())
		p.parse_text('bad_named_return.v', source)
		assert p.diagnostics.len > 0, source
	}
}

fn test_reusable_specification_predicates_expand_in_contracts() {
	source := 'spec fn bounded(x u32) bool { return x < 100 }
	spec fn same(a u32, b u32) bool { return a == b }
	fn identity(value u32) u32
		requires bounded(value)
		ensures same(value, result)
	{ return value }'
	mut prefs := pref.new_preferences()
	prefs.preserve_fn_contracts = true
	mut p := Parser.new(prefs)
	a := p.parse_text('spec.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	functions := a.nodes.filter(it.kind == .fn_decl)
	assert functions.len == 1
	children := a.children_of(&functions[0])
	assert a.node(children[1]).kind == .fn_contract
	assert a.child_node(a.node(children[1]), 0).kind == .prefix
	assert a.node(children[2]).kind == .fn_contract
}

fn test_specification_functions_reject_effectful_and_mismatched_arguments() {
	for source in [
		'spec fn pred(x int) bool { return helper(x) }',
		'spec fn pred(x int) bool { return pred(x) }',
		'spec fn pred(x int) int { return x }',
		'spec fn pred(x int) bool { return x > 0 } fn f(x u32) requires pred(x) {}',
		'spec fn pred(x int) bool { return x > 0 } fn f(x int) requires pred(x + 1) {}',
		'spec fn pred(x int) bool { return true } fn f(x int) int requires pred(result) { return x }',
	] {
		mut p := Parser.new(pref.new_preferences())
		p.parse_text('bad_spec.v', source)
		assert p.diagnostics.len > 0, source
	}
}

fn test_specification_interface_inherits_into_explicit_methods() {
	source := 'spec interface Stepper {
		step(x u32) u32 {
			requires x < 100
			ensures result == x + 1
		}
	}
	struct Counter implements Stepper {}
	fn (c Counter) step(value u32) u32 { return value + 1 }'
	for preserve in [false, true] {
		mut prefs := pref.new_preferences()
		prefs.preserve_fn_contracts = preserve
		mut p := Parser.new(prefs)
		a := p.parse_text('trait.v', source)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		methods := a.nodes.filter(it.kind == .fn_decl)
		assert methods.len == 1
		assert (methods[0].flags & flat.node_flag_inherited_spec_contract) != 0
		children := a.children_of(&methods[0])
		if preserve {
			assert a.node(children[2]).kind == .fn_contract
			assert a.child_node(a.child_node(a.node(children[2]), 0), 0).value == 'value'
		} else {
			assert a.node(children[2]).kind == .defer_stmt
			assert a.node(children[3]).kind == .assert_stmt
		}
	}
}

fn test_specification_interface_rejects_missing_direct_implementation() {
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('trait.v', 'spec interface Stepper { step(x u32) u32 { ensures result == x } }
	struct Counter implements Stepper {}')
	assert p.diagnostics.any(it.message.contains('implemented directly'))
}

fn test_function_contract_custom_messages_on_requires_and_ensures() {
	source := "fn scale(a int) int requires a > 0 : 'a must be greater than zero' ensures result > 0 : 'result must be positive' { return a * 2 }"
	for preserve in [false, true] {
		mut prefs := pref.new_preferences()
		prefs.preserve_fn_contracts = preserve
		mut p := Parser.new(prefs)
		a := p.parse_text('contract_messages.v', source)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		functions := a.nodes.filter(it.kind == .fn_decl)
		assert functions.len == 1
		children := a.children_of(&functions[0])
		if preserve {
			assert children.len == 4
			req := a.node(children[1])
			assert req.kind == .fn_contract && req.value == 'requires'
			assert req.children_count == 2
			assert a.child_node(req, 1).kind == .string_literal
			assert a.child_node(req, 1).value == 'a must be greater than zero'
			ens := a.node(children[2])
			assert ens.kind == .fn_contract && ens.value == 'ensures'
			assert ens.children_count == 2
			assert a.child_node(ens, 1).kind == .string_literal
			assert a.child_node(ens, 1).value == 'result must be positive'
		} else {
			deferred_id := children.filter(a.node(it).kind == .defer_stmt)
			assert deferred_id.len == 1
			deferred := a.node(deferred_id[0])
			assert deferred.value == flat.fn_contract_runtime_marker
			post := a.child_node(a.child_node(deferred, 0), 0)
			assert post.kind == .assert_stmt && post.children_count == 2
			assert a.child_node(post, 1).kind == .string_literal
			assert a.child_node(post, 1).value == 'result must be positive'
			pre_id := children.filter(a.node(it).kind == .assert_stmt
				&& a.node(it).value == flat.fn_contract_runtime_marker)
			assert pre_id.len == 1
			pre := a.node(pre_id[0])
			assert pre.children_count == 2
			assert a.child_node(pre, 1).kind == .string_literal
			assert a.child_node(pre, 1).value == 'a must be greater than zero'
		}
	}
}

fn test_function_contract_multiple_clauses_keep_their_own_messages() {
	source := "fn clamp(a int) int
		requires a > 0 : 'a must be positive'
		requires a < 100
		ensures result > 0 : 'output positive'
		ensures result < 200 : 'output bounded'
	{ return a }"
	for preserve in [false, true] {
		mut prefs := pref.new_preferences()
		prefs.preserve_fn_contracts = preserve
		mut p := Parser.new(prefs)
		a := p.parse_text('contract_messages_multi.v', source)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		function := a.nodes.filter(it.kind == .fn_decl)[0]
		children := a.children_of(&function)
		if preserve {
			clauses := children.filter(a.node(it).kind == .fn_contract)
			assert clauses.len == 4
			assert a.child_node(a.node(clauses[0]), 1).value == 'a must be positive'
			assert a.node(clauses[1]).children_count == 1
			assert a.child_node(a.node(clauses[2]), 1).value == 'output positive'
			assert a.child_node(a.node(clauses[3]), 1).value == 'output bounded'
			assert a.node(clauses[3]).pos.offset < a.node(children.last()).pos.offset
		} else {
			asserts := a.nodes.filter(it.kind == .assert_stmt)
			assert asserts.len == 4
			expected := ['a must be positive', 'requires contract failed', 'output positive',
				'output bounded']
			for i, assert_node in asserts {
				assert assert_node.children_count == 2
				assert a.child_node(assert_node, 1).value == expected[i]
			}
		}
	}
}

fn test_function_contract_message_accepts_constant_string_expression() {
	source := "fn f(a int) int requires a > 0 : 'a must be ' + 'positive' ensures result > 0 : ('result ok') { return a }"
	for preserve in [false, true] {
		mut prefs := pref.new_preferences()
		prefs.preserve_fn_contracts = preserve
		mut p := Parser.new(prefs)
		a := p.parse_text('contract_const_message.v', source)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		if preserve {
			clauses := a.nodes.filter(it.kind == .fn_contract)
			assert clauses.len == 2
			assert a.child_node(clauses[0], 1).value == 'a must be positive'
			assert a.child_node(clauses[1], 1).value == 'result ok'
		} else {
			asserts := a.nodes.filter(it.kind == .assert_stmt)
			assert asserts.len == 2
			assert a.child_node(asserts[0], 1).value == 'a must be positive'
			assert a.child_node(asserts[1], 1).value == 'result ok'
		}
	}
}

fn test_function_contract_message_rejects_malformed_and_non_string_expressions() {
	for source in [
		'fn f(a int) int requires a > 0 : { return a }',
		'fn f(a int) int requires a > 0 : ensures result > 0 { return a }',
		'fn f(a int) int requires a > 0 : , { return a }',
		'fn f(a int) int requires a > 0 : 42 { return a }',
		'fn f(a int) int requires a > 0 : a { return a }',
		'fn f(a int) int requires a > 0 : true { return a }',
		"fn f(a int) int ensures result > 0 : 'msg' + a { return a }",
	] {
		for preserve in [false, true] {
			mut prefs := pref.new_preferences()
			prefs.preserve_fn_contracts = preserve
			mut p := Parser.new(prefs)
			p.parse_text('bad_contract_message.v', source)
			assert p.diagnostics.any(it.message.contains('function contract message')), '${source}: expected a message diagnostic, got ${p.diagnostics}'
		}
	}
}
