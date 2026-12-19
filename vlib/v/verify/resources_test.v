module verify

import os

const cell_decl = 'struct Cell {
mut:
	value int
}
'

const echo_decl = 'fn echo(x int) int { return x }\n'

const cell_snapshot_source = cell_decl + 'fn (c Cell) get() int { return c.value }
fn read_snapshot(p &Cell) int {
	snapshot := *p
	return snapshot.get()
}
fn f(n int) {
	mut p := &Cell{value:n}
	alias := p
	snapshot := *alias
	p.value = 9
	assert snapshot.get() == n
	assert read_snapshot(alias) == 9
	mut cell := Cell{value:n}
	local_ref := &cell
	local_snapshot := *local_ref
	cell.value = 8
	assert local_snapshot.get() == n
	assert read_snapshot(local_ref) == 8
}'

fn test_reference_snapshots_resolve_value_methods() ! {
	program := generate('snapshots.v', cell_snapshot_source, 64)!
	assert program.functions == 3
	assert program.obligations.len == 4
	for goal in program.obligations {
		assert 'Cell.get' in goal.dependencies
		assert 'read_snapshot' in goal.dependencies
	}
}

fn test_resource_unsupported_forms_discard_partial_proofs() ! {
	for source in [
		'fn f() { mut x := 1; mut p := &x; *p = 2 }',
		'fn f() { x := 1; p := &x; q := &p }',
		'fn f() { mut x := 1; y := 2; mut p := &x; p = &y }',
		'fn f() &int { x := 1; return &x }',
		'fn f() { x := 1; p := &x; assert p == p }',
		'fn f() { x := 1; { p := &x }; assert *p == x }',
		cell_decl + 'fn f() { mut p := &Cell{}; for p.value < 2 { assert p.value <= 2, "invariant"; p.value += 1 } }',
		cell_decl + 'fn f(p &Cell) { mut alias := p; alias.value = 1 }',
		'fn f() { c := chan int{}; c <- 1 }',
		'fn f() { c := chan i64{cap:268435456}; c <- 1 }',
		'fn f(n int) { c := chan int{cap:n}; c <- 1 }',
		'fn f() { c := chan int{cap:1}; alias := c; alias <- 1 }',
		'fn f() { c := chan int{cap:1}; c.close() }',
		'fn f() { c := chan int{cap:1}; c <- false }',
		'fn f() { c := chan int{cap:1}; for c.len == 0 { assert c.len <= 1, "invariant"; c <- 1 } }',
		'fn f() { c := chan int{cap:1}; x := if true { c <- 1; 0 } else { 1 } }',
		echo_decl + 'fn f() { t := spawn echo(1); alias := t; x := alias.wait() }',
		echo_decl + 'fn f() { spawn echo(1) }',
		'fn read(p &int) int { return *p }\nfn f() { x := 1; t := spawn read(&x); y := t.wait() }',
	] {
		program := generate_partial('unsupported.v', source + '\nfn caller() { assert true; f() }', 64)!
		assert program.skipped.any(it.function_name == 'f'), source
		// `caller` makes an abstract call; no partial query of `f` survives.
		assert !program.obligations.any(it.function_name == 'f'), source
		assert program.obligations.all(it.dependencies.len == 0), source
	}
}

fn test_worker_and_reference_reader_dependencies() ! {
	source := echo_decl + 'fn read(p &int) int { return *p }
	fn f(x int) { t := spawn echo(x); y := t.wait(); assert read(&y) == x }'
	program := generate('deps.v', source, 64)!
	last := program.obligations.last()
	assert last.function_name == 'f'
	assert 'read' in last.dependencies
	assert 'echo' in last.dependencies
}

fn test_local_memory_and_concurrency_with_solver() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	path := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		eprintln('Skipping resource solver tests: install ${kind}')
		return
	}
	mut solver := new_solver(SolverConfig{ kind: kind, executable: path, timeout_ms: 5000 })!
	for bits in [32, 64] {
		for source in [
			cell_snapshot_source,
			'fn read(p &int) int { return *p }
			fn f(flag bool) {
				mut x := 1
				p := &x
				q := p
				if flag { x = 3 }
				assert !flag || *p == 3
				assert flag || read(q) == 1
				x = 7
				assert read(&x) == *q
			}',
			cell_decl + 'fn read(p &Cell) int { return p.value }
			fn f(flag bool) {
				mut a := &Cell{value:1}
				b := a
				other := &Cell{value:1}
				copy := *a
				defer { assert b.value == 5 }
				if flag { a.value += 1 } else { a.value = 3 }
				assert !flag || read(b) == 2
				assert flag || b.value == 3
				assert copy.value == 1 && other.value == 1
				a.value = 5
			}',
			cell_decl + 'fn f() {
				mut a := Cell{value:2}
				mut p := &a
				p.value = 3
				assert a.value == 3
				a = Cell{value:4}
				assert p.value == 4
			}',
			'fn f() {
				ch := chan int{cap:2}
				for i in 0 .. 4 {
					ch <- i
					v := <-ch
					assert v == i
				}
				assert ch.len == 0
			}',
			'fn f(flag bool) {
				ch := chan bool{cap:2}
				ch <- false
				if flag {
					first := <-ch
					assert !first
					ch <- true
				} else { ch <- false }
				assert ch.cap == 2
				next := <-ch
				assert next == flag
				assert flag || ch.len == 1
			}',
			echo_decl + 'fn f(n int) {
				mut x := n
				t := spawn echo(x)
				x = 0
				u := spawn echo(x)
				second := u.wait()
				first := t.wait()
				assert first == n && second == 0
			}',
			echo_decl + 'fn f(flag bool) {
				t := spawn echo(3)
				if flag { a := t.wait(); assert a == 3 }
				if !flag { b := t.wait(); assert b == 3 }
			}',
			'fn worker(n int) int requires n > 0 ensures result == n { return n }
			fn f() { t := spawn worker(4); v := t.wait(); assert v == 4 }',
		] {
			program := generate('proof.v', source, bits)!
			assert program.obligations.len > 0
			for goal in program.obligations {
				res := solver.check(goal)!
				assert res.status == .proved, '${goal.description}: ${res.detail}'
			}
		}
		for source in [
			cell_snapshot_source.replace('assert snapshot.get() == n', 'assert snapshot.get() == 9'),
			'fn f() { mut x := 1; p := &x; x = 2; assert *p == 1 }',
			cell_decl + 'fn f() { mut p := &Cell{}; q := p; p.value = 4; assert q.value == 0 }',
			cell_decl + 'fn f() { mut a := &Cell{}; b := &Cell{}; a.value = 3; assert b.value == 3 }',
			cell_decl + 'fn f() { mut p := &Cell{value: max_int}; p.value += 1 }',
			'fn f() { c := chan int{cap:1}; x := <-c }',
			'fn f(flag bool) { c := chan int{cap:1}; if flag { c <- 2 }; c <- 3 }',
			'fn f() { c := chan int{cap:2}; c <- 1; c <- 2; x := <-c; assert x == 2 }',
			echo_decl + 'fn f(flag bool) { t := spawn echo(3); if flag { a := t.wait() }; b := t.wait() }',
			'fn positive(x int) int requires x > 0 { return x }
			fn f() { t := spawn positive(0); y := t.wait() }',
		] {
			program := generate('bad.v', source, bits)!
			mut failed := false
			for goal in program.obligations {
				if solver.check(goal)!.status == .disproved { failed = true }
			}
			assert failed, source
		}
	}
}
