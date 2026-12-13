module types

import v.flat
import v.parser
import v.pref

fn test_semantic_forks_inherit_comptime_methods_scan() {
	source := 'module main
fn identity[T](value T) T { return value }
fn forward[T](value T) T { return identity[T](value) }
fn main() {}
'
	for scoped in [false, true] {
		mut p := parser.Parser.new(pref.new_preferences())
		a := p.parse_text('comptime_methods_scan.v', source)
		assert p.diagnostics.len == 0, '${p.diagnostics}'
		mut tc := TypeChecker.new(a)
		tc.scope_parallel_check_workers = scoped
		tc.collect(a)
		// Both the dispatcher and direct serial clients must warm their parent
		// checker before creating disposable generic-body forks.
		if scoped {
			_ = tc.check_semantics_opt(false)
		} else {
			tc.check_semantics()
		}
		assert tc.errors.len == 0, '${tc.errors}'
		scanned_len := tc.a.nodes.len
		assert tc.comptime_methods_scan_ast == voidptr(tc.a)
		assert tc.comptime_methods_scan_len == scanned_len
		assert !tc.comptime_methods_loop_found

		mut forked := tc.fork_for_parallel_check()
		// Inspect inherited state before asking the fork to scan: a cold fork
		// could otherwise produce the same answer by scanning the whole AST.
		assert forked.comptime_methods_scan_ast == voidptr(tc.a)
		assert forked.comptime_methods_scan_len == scanned_len
		assert !forked.comptime_methods_loop_found

		tc.a.add_val(.comptime_for, 'f|fields')
		assert !forked.comptime_methods_loop_exists()
		assert forked.comptime_methods_scan_len == tc.a.nodes.len
		assert tc.comptime_methods_scan_len == scanned_len

		// Forks share the growing AST, while each owns its scan progress and
		// result. A positive answer in one fork must not modify its parent.
		tc.a.add_val(.comptime_for, 'm|methods')
		assert forked.comptime_methods_loop_exists()
		assert !tc.comptime_methods_loop_found
		assert tc.comptime_methods_scan_len == scanned_len
		assert tc.comptime_methods_loop_exists()
	}
}

fn test_comptime_methods_loop_exists_rescans_appended_nodes() {
	mut a := flat.FlatAst.new()
	a.add_val(.ident, 'm')
	a.add_val(.comptime_for, 'f|fields')
	mut tc := TypeChecker.new(&a)
	assert !tc.comptime_methods_loop_exists()
	// Nodes appended after a negative answer must still be seen.
	tc.a.add_val(.comptime_for, 'm|methods')
	assert tc.comptime_methods_loop_exists()
	assert tc.comptime_methods_loop_exists()
}

fn test_comptime_methods_loop_exists_resets_for_another_ast() {
	mut first := flat.FlatAst.new()
	first.add_val(.comptime_for, 'm|methods')
	mut tc := TypeChecker.new(&first)
	assert tc.comptime_methods_loop_exists()
	mut second := flat.FlatAst.new()
	second.add_val(.comptime_for, 'v|values')
	tc.a = &second
	assert !tc.comptime_methods_loop_exists()
}
