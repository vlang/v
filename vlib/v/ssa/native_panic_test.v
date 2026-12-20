module ssa

import os
import v.parser
import v.pref
import v.types

// build_panic_fixture builds `source` for arm64 with bounds checks, with
// `recover` among the used functions, so that panics unwind.
fn build_panic_fixture(name string, source string, used []string) &Module {
	path := os.join_path(os.vtmp_dir(), 'ssa_${name}_${os.getpid()}.v')
	defer { os.rm(path) or {} }
	os.write_file(path, source) or { panic(err) }
	mut preferences := pref.new_preferences()
	preferences.backend = 'arm64'
	mut p := parser.Parser.new(preferences)
	mut a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.annotate_types()
	assert tc.errors.len == 0, tc.errors.str()
	mut used_fns := map[string]bool{}
	for fn_name in used {
		used_fns[fn_name] = true
	}
	return build_with_options(a, used_fns, tc, BuildOptions{
		bounds_checks: true
	})
}

fn (m &Module) func_named(name string) Function {
	return m.funcs.filter(it.name == name)[0]
}

// calls_then_unreachable reports whether a block of `func` calls `callee` and
// then ends in `unreachable`, which traps when the panic stub returns.
fn (m &Module) calls_then_unreachable(func Function, callee string) bool {
	for block_id in func.blocks {
		instrs := m.blocks[block_id].instrs
		if instrs.len < 2 {
			continue
		}
		last := m.instrs[m.values[instrs.last()].index]
		if last.op != .unreachable {
			continue
		}
		for value_id in instrs {
			instr := m.instrs[m.values[value_id].index]
			if instr.op == .call && instr.operands.len > 0
				&& m.values[instr.operands[0]].name == callee {
				return true
			}
		}
	}
	return false
}

fn test_bounds_failure_unwinds_when_recover_is_used() {
	m := build_panic_fixture('bounds_recover', 'module main
fn f() {
    defer {
        if m := recover() { println(m) }
    }
}
fn main() {
    f()
    a := [1, 2, 3]
    i := a.len + 2
    println(a[i])
    println(a[1..i])
}
',
		['main', 'f', 'recover'])
	main_fn := m.func_named('main')
	assert !m.calls_then_unreachable(main_fn, bounds_panic_fn_name), 'a failed bounds check must unwind to the panic cleanup, not trap'
	mut unwinds := false
	for block_id in main_fn.blocks {
		block := m.blocks[block_id]
		if !block.name.starts_with('bounds_fail') || block.instrs.len == 0 {
			continue
		}
		last := m.instrs[m.values[block.instrs.last()].index]
		assert last.op == .jmp, 'bounds failure block ends in ${last.op}'
		assert m.blocks[int(last.operands[0])].name.starts_with('panic_cleanup')
		unwinds = true
	}
	assert unwinds, 'main has no bounds failure block'
	helper := m.func_named(bounds_panic_fn_name)
	assert !m.calls_then_unreachable(helper, 'panic'), 'the bounds panic helper must return to its caller under recovery'
}

fn test_bounds_failure_traps_without_recover() {
	m := build_panic_fixture('bounds_no_recover', 'module main
fn main() {
    a := [1, 2, 3]
    i := a.len + 2
    println(a[i])
}
',
		['main'])
	assert m.calls_then_unreachable(m.func_named('main'), bounds_panic_fn_name)
}

fn test_panic_cleanup_runs_defers_without_a_panic_in_flight() {
	m := build_panic_fixture('cleanup_clears_flag', 'module main
fn boom() int {
    panic("boom")
}
fn s() int {
    n := 7
    defer {
        println("defer \${n}")
        if msg := recover() { println(msg) }
    }
    return boom()
}
fn main() {
    println(s())
}
',
		['main', 's', 'boom', 'recover'])
	func := m.func_named('s')
	mut cleared := false
	for block_id in func.blocks {
		block := m.blocks[block_id]
		if !block.name.starts_with('panic_cleanup') {
			continue
		}
		for value_id in block.instrs {
			instr := m.instrs[m.values[value_id].index]
			if instr.op == .store && m.values[instr.operands[1]].name == panic_active_global
				&& m.values[instr.operands[0]].name == '0' {
				cleared = true
			}
		}
	}
	assert cleared, 'the cleanup must clear the panic flag before the deferred blocks call functions'
}

fn test_panic_in_deferred_body_returns_to_the_caller() {
	m := build_panic_fixture('defer_panic', 'module main
fn r() {
    defer {
        if m := recover() { println(m) }
    }
}
fn closer() int {
    defer {
        panic("close failed")
    }
    println("working")
    return 1
}
fn main() {
    r()
    println(closer())
    defer {
        panic("main defer")
    }
}
',
		['main', 'r', 'closer', 'recover'])
	closer := m.func_named('closer')
	assert !m.calls_then_unreachable(closer, 'panic'), 'a panic in a deferred body must not run into a trap when the panic stub returns'
	mut returns := false
	for block_id in closer.blocks {
		instrs := m.blocks[block_id].instrs
		for i, value_id in instrs {
			instr := m.instrs[m.values[value_id].index]
			if instr.op == .call && instr.operands.len > 0
				&& m.values[instr.operands[0]].name == 'panic' {
				assert i + 1 < instrs.len
				next := m.instrs[m.values[instrs[i + 1]].index]
				assert next.op == .ret, 'the panic call in the deferred body is followed by ${next.op}'
				returns = true
			}
		}
	}
	assert returns, 'closer has no panic call'
	// main has no caller: the panic in its deferred body exits the program.
	main_fn := m.func_named('main')
	mut exits := false
	for block_id in main_fn.blocks {
		mut panicked := false
		for value_id in m.blocks[block_id].instrs {
			instr := m.instrs[m.values[value_id].index]
			if instr.op != .call || instr.operands.len == 0 {
				continue
			}
			callee := m.values[instr.operands[0]].name
			if callee == 'panic' {
				panicked = true
			} else if panicked && callee == 'exit' {
				exits = true
			}
		}
	}
	assert exits, 'a panic in the deferred body of main must exit, not trap'
}

// has_panic_check_after reports whether a call of `callee` in `func` is the
// last instruction before the load of the panic flag that checks it.
fn (m &Module) has_panic_check_after(func Function, callee string) bool {
	for block_id in func.blocks {
		instrs := m.blocks[block_id].instrs
		for i, value_id in instrs {
			instr := m.instrs[m.values[value_id].index]
			if instr.op != .call || instr.operands.len == 0
				|| m.values[instr.operands[0]].name != callee || i + 1 >= instrs.len {
				continue
			}
			next := m.instrs[m.values[instrs[i + 1]].index]
			if next.op == .load && m.values[next.operands[0]].name == panic_active_global {
				return true
			}
		}
	}
	return false
}

fn test_slice_calls_check_for_a_panic() {
	m := build_panic_fixture('slice_check', 'module main
fn r() {
    defer {
        if m := recover() { println(m) }
    }
}
fn main() {
    r()
    a := [1, 2, 3]
    j := 1
    println(a[2..j])
}
',
		['main', 'r', 'recover'])
	assert m.has_panic_check_after(m.func_named('main'), 'array_slice'), 'a panic raised by array_slice must unwind right after the call'
}

// panic_target_of returns the block a panic check right after a call of
// `callee` in `func` branches to when the panic flag is set, or -1.
fn (m &Module) panic_target_of(func Function, callee string) int {
	for block_id in func.blocks {
		instrs := m.blocks[block_id].instrs
		for i, value_id in instrs {
			instr := m.instrs[m.values[value_id].index]
			if instr.op != .call || instr.operands.len == 0
				|| m.values[instr.operands[0]].name != callee || i + 2 >= instrs.len {
				continue
			}
			load := m.instrs[m.values[instrs[i + 1]].index]
			br := m.instrs[m.values[instrs[i + 2]].index]
			if load.op == .load && m.values[load.operands[0]].name == panic_active_global
				&& br.op == .br {
				return int(br.operands[1])
			}
		}
	}
	return -1
}

// reaches_block reports whether a block whose name starts with `prefix` is
// reachable from `start`.
fn (m &Module) reaches_block(start int, prefix string) bool {
	mut seen := map[int]bool{}
	mut pending := [start]
	for pending.len > 0 {
		block_id := pending.pop()
		if block_id in seen {
			continue
		}
		seen[block_id] = true
		if m.blocks[block_id].name.starts_with(prefix) {
			return true
		}
		for value_id in m.blocks[block_id].instrs {
			instr := m.instrs[m.values[value_id].index]
			if instr.op == .br && instr.operands.len == 3 {
				pending << int(instr.operands[1])
				pending << int(instr.operands[2])
			} else if instr.op == .jmp && instr.operands.len == 1 {
				pending << int(instr.operands[0])
			}
		}
	}
	return false
}

fn test_panic_cleanup_runs_defers_registered_after_the_first_call() {
	m := build_panic_fixture('late_defer', 'module main
fn boom() {
    panic("boom")
}
fn work() {
    println("start")
    defer {
        println("work defer")
    }
    boom()
}
fn top() {
    defer {
        if m := recover() { println(m) }
    }
    work()
}
fn main() {
    top()
}
',
		['main', 'top', 'work', 'boom', 'recover'])
	work := m.func_named('work')
	target := m.panic_target_of(work, 'boom')
	assert target >= 0, 'the call of boom has no panic check'
	assert m.reaches_block(target, 'defer_run'), 'the cleanup of a panic after a defer statement must run that deferred block'
}

fn test_callee_panic_stops_a_deferred_body() {
	m := build_panic_fixture('defer_callee_panic', 'module main
fn helper() {
    panic("helper")
}
fn f() {
    defer {
        helper()
        println("after helper in defer")
    }
    println("f body")
}
fn top() {
    defer {
        if m := recover() { println(m) }
    }
    f()
}
fn main() {
    top()
}
',
		['main', 'top', 'f', 'helper', 'recover'])
	f := m.func_named('f')
	target := m.panic_target_of(f, 'helper')
	assert target >= 0, 'a call in a deferred body must check for a panic'
	// The panic leaves the function at once, skipping the rest of the body.
	instrs := m.blocks[target].instrs
	assert instrs.len == 1 && m.instrs[m.values[instrs[0]].index].op == .ret, 'a panic raised by a call in a deferred body must stop that body'
}

// has_indirect_panic_check reports whether every indirect call in `func` is
// followed at once by the load of the panic flag that checks it.
fn (m &Module) has_indirect_panic_check(func Function) bool {
	mut found := false
	for block_id in func.blocks {
		instrs := m.blocks[block_id].instrs
		for i, value_id in instrs {
			instr := m.instrs[m.values[value_id].index]
			if instr.op != .call_indirect {
				continue
			}
			found = true
			if i + 1 >= instrs.len {
				return false
			}
			next := m.instrs[m.values[instrs[i + 1]].index]
			if next.op != .load || m.values[next.operands[0]].name != panic_active_global {
				return false
			}
		}
	}
	return found
}

fn test_fn_value_calls_check_for_a_panic() {
	m := build_panic_fixture('fn_value_check', 'module main
fn boom() {
    panic("boom")
}
fn guard(name string, cb fn ()) {
    defer {
        if m := recover() { println("\${name} rec \${m}") }
    }
    cb()
    println("after")
}
fn main() {
    guard("plain", boom)
    println("done")
}
',
		['main', 'guard', 'boom', 'recover'])
	assert m.has_indirect_panic_check(m.func_named('guard')), 'a panic raised through a function value must unwind right after the call'
}
