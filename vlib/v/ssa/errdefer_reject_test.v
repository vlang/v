module ssa

import v.parser
import v.pref

fn test_ssa_rejects_errdefer() {
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_text('errdefer_reject_test.v', 'fn main() {
	errdefer { println("cleanup") }
	println("ok")
}
')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut caught := ''
	defer {
		if m := recover() {
			caught = m
		}
	}
	_ = build_with_options(a, map[string]bool{}, unsafe { nil }, BuildOptions{})
	assert caught.contains('`errdefer` is not supported on the SSA backends'), 'expected SSA errdefer diagnostic, got: ${caught}'
}
