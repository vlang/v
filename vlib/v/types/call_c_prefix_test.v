module types

import v.parser
import v.pref

fn test_c_call_prefix_guard_preserves_external_and_ordinary_calls() {
	cases := [
		'fn C.abs(value int) int\nfn main() { _ = C.abs(1) }',
		'fn main() { C.missing(1) }',
		'fn accept(a int, b int, c string) {}\nfn main() { accept(1, 2, "ok") }',
		'fn pair() (int, string) { return 1, "ok" }\nfn accept(a int, b string) {}\nfn main() { accept(pair()) }',
		'fn pair() (int, int) { return 1, 2 }\nfn accept(a string, b int, c int) {}\nfn main() { accept("ok", pair()) }',
		'fn accept(a int, values ...int) {}\nfn main() { values := [2, 3]; accept(1, 2, 3); accept(1, ...values) }',
		'fn pair() (int, int) { return 1, 2 }\nfn accept(values ...int) {}\nfn main() { accept(pair()) }',
		'fn main() { println([1, 2]); eprintln("ok"); print(1) }',
		'fn accept(a []int, b []string) {}\nfn main() { accept([], []); accept(if true { [1] } else { [] }, []) }',
		'fn accept(a fn (int) int, b []int) {}\nfn main() { accept(fn (v int) int { return v + 1 }, []) }',
		'struct Box[T] { value T }\nfn accept(a Box[int], b int) {}\nfn main() { accept(Box{value: 1}, 2) }',
		'@[params]\nstruct Options { value int }\nfn accept(a int, options Options) {}\nfn main() { accept(1, value: 2); accept(1) }',
		'fn accept(a int, b ?int) {}\nfn main() { accept(1); accept(1, none) }',
		'fn main() { mut a := [[1]]; a.insert(0, []); a.prepend([]); _ = a.map(it.len) }',
		'fn accept(a int, b int) {}\nfn main() { accept(...[1, 2]) }',
		'fn pair() (int, int) { return 1, 2 }\nfn accept(a int, b int) {}\nfn main() { accept(pair(), 3); accept(1, "bad"); accept() }',
		'fn generic[T](a T, b []T) {}\nfn main() { generic(1, []); generic[int](2, [3]) }',
		'struct Holder { callback fn (int, []int) }\nfn accept(a int, b []int) {}\nfn main() { h := Holder{callback: accept}; h.callback(1, []) }',
		'fn empty[T]() {}\nfn main() { empty(); empty[int](); }',
	]
	for index, source in cases {
		path := 'call_c_prefix_${index}.v'
		input := 'module main\n' + source + '\n'
		for scoped in [false, true] {
			for trusted in [false, true] {
				mut p := parser.Parser.new(pref.new_preferences())
				a := p.parse_text(path, input)
				assert p.diagnostics.len == 0, '${index}: ${p.diagnostics}'
				mut tc := TypeChecker.new(a)
				tc.scope_parallel_check_workers = scoped
				tc.collect(a)
				_ = tc.check_semantics_opt(false)
				tc.trust_checked_expr_types = trusted
				tc.annotate_types()
				expected_errors := [0, 1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 3, 1, 0, 1]
				assert tc.errors.len == expected_errors[index], '${index}: ${tc.errors}'
			}
		}
	}
}

fn test_explicit_c_fn_decls_require_c_prefix() {
	for fast_mode in [false, true] {
		mut p := parser.Parser.new(pref.new_preferences())
		a := p.parse_text('explicit_c_decls.v', 'module main\nfn C.labs(a i64) i64\nfn C.printf(fmt &char, ...) int\nfn JS.alert(msg string)\nfn plain_bodyless(a int) int\nfn main() {}\n')
		assert p.diagnostics.len == 0, '${p.diagnostics}'
		mut c_nodes := map[string]bool{}
		for node in a.nodes {
			if node.kind == .c_fn_decl {
				c_nodes[node.value] = node.is_explicit_c_fn()
			}
		}
		assert c_nodes['labs'] == true
		assert c_nodes['printf'] == true
		assert c_nodes['alert'] == false
		assert c_nodes['plain_bodyless'] == false
		mut tc := TypeChecker.new(a)
		tc.valid_diagnostic_fast = fast_mode
		tc.collect(a)
		assert 'C.labs' in tc.fn_ret_types
		assert 'labs' !in tc.fn_ret_types
		assert 'C.labs' in tc.fn_param_types
		assert 'labs' !in tc.fn_param_types
		assert 'C.printf' in tc.fn_ret_types
		assert 'printf' !in tc.fn_ret_types
		assert tc.c_variadic_fns['C.printf']
		assert !tc.c_variadic_fns['printf']
	}

	mut p_err := parser.Parser.new(pref.new_preferences())
	a_err := p_err.parse_text('bare_c_use.v', 'module main\nfn C.labs(a i64) i64\nfn C.printf(fmt &char, ...) int\nfn main() {\n\t_ = labs(-1)\n\tprintf(c"hi")\n\tf := labs\n\t_ = f\n}\n')
	assert p_err.diagnostics.len == 0, '${p_err.diagnostics}'
	mut tc_err := TypeChecker.new(a_err)
	tc_err.diagnose_unknown_calls = true
	tc_err.collect(a_err)
	_ = tc_err.check_semantics_opt(false)
	msgs := tc_err.errors.map(it.msg)
	assert 'unknown function: labs' in msgs, '${msgs}'
	assert 'unknown function: printf' in msgs, '${msgs}'
	assert 'undefined variable: `labs`' in msgs, '${msgs}'

	mut p_ok := parser.Parser.new(pref.new_preferences())
	a_ok := p_ok.parse_text('valid_c_and_v_same_name.v', 'module main\nfn C.labs(a i64) i64\nfn C.printf(fmt &char, ...) int\nfn labs(a i64) i64 { return a + 1 }\nfn printf(s string) string { return s }\nfn main() {\n\t_ = C.labs(-1)\n\tf := C.labs\n\t_ = f(-2)\n\t_ = labs(1)\n\t_ = printf("ok")\n}\n')
	assert p_ok.diagnostics.len == 0, '${p_ok.diagnostics}'
	mut tc_ok := TypeChecker.new(a_ok)
	tc_ok.diagnose_unknown_calls = true
	tc_ok.collect(a_ok)
	_ = tc_ok.check_semantics_opt(false)
	assert tc_ok.errors.len == 0, '${tc_ok.errors}'
	assert tc_ok.c_variadic_fns['C.printf']
	assert !tc_ok.c_variadic_fns['printf']

	mut p_tr := parser.Parser.new(pref.new_preferences())
	a_tr := p_tr.parse_text('translated_bodyless.v', '@[translated]\nmodule main\nfn labs(a i64) i64\nfn main() { _ = labs(-1) }\n')
	assert p_tr.diagnostics.len == 0, '${p_tr.diagnostics}'
	mut tc_tr := TypeChecker.new(a_tr)
	tc_tr.diagnose_unknown_calls = true
	tc_tr.collect(a_tr)
	_ = tc_tr.check_semantics_opt(false)
	assert tc_tr.errors.len == 0, '${tc_tr.errors}'
}
