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

fn test_function_contract_words_remain_contextual() {
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('contextual.v', 'fn requires(ensures int) int { result := ensures + 1; return result }
fn ensures(requires int) int { return requires }
')
	assert p.diagnostics.len == 0, p.diagnostics.str()
}

fn test_function_contracts_reject_unsupported_scope_and_source_forms() {
	cases := {
		'fn f(a int) int requires result > 0 { return a }':                         '`result` is available only'
		'fn f(a int) ensures result > a {}':                                        '`result` is available only'
		'fn f(result int) int ensures result > 0 { return result }':                '`result` is reserved'
		'fn f(mut a int) int ensures result > 0 { return a }':                      'named immutable'
		'fn f(a []int) int ensures result > 0 { return 1 }':                        'named immutable'
		'fn f(a &int) int ensures result > 0 { return 1 }':                         'named immutable'
		'fn f(a int = 1) int ensures result > 0 { return a }':                      'default parameter values'
		'fn f[T](a T) int ensures result > 0 { return 1 }':                         'unsupported on methods'
		'fn (a int) f() int ensures result > 0 { return a }':                       'unsupported on methods'
		'fn C.f(a int) int ensures result > 0':                                     'unsupported on methods'
		'@[inline]\nfn f(a int) int ensures result > 0 { return a }':               'attributed functions'
		'fn f(a int) []int ensures a > 0 { return [a] }':                           'return type'
		'fn f(a int) int ensures result > 0 requires a > 0 { return a }':           'must precede'
		'fn f(a int) int requires { return a }':                                    'requires a boolean expression'
		'fn f(a int) int requires , { return a }':                                  'requires a boolean expression'
		'fn f(a int) int ensures result > 0':                                       'require a function body'
		'fn f(a int) int ensures result > global_value { return a }':               'unsupported name'
		'fn f(a int) int ensures helper(a) { return a }':                           'unsupported name'
		'fn f(a int) int ensures a(a) { return a }':                                'unsupported expression'
		'fn f(a int) int ensures a++ > 0 { return a }':                             'pure scalar expressions'
		'fn f(a int) int ensures &a == &a { return a }':                            'unsupported expression'
		'fn f(a int) int ensures a.field > 0 { return a }':                         'pure scalar expressions'
		'fn f(a int) int ensures \$if true { true } \$else { false } { return a }': 'pure scalar expressions'
		'fn f(a int) int ensures @LINE == @LINE { return a }':                      'compile-time expressions'
		'fn f(a int) int ensures unsafe { true } { return a }':                     'pure scalar expressions'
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
