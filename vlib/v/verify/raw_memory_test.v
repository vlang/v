module verify

import os

// Raw pointers, C constants, `lock` blocks, generic methods and calls with
// several results that can fail: each is translated without knowing its value.

fn raw_config() ?SolverConfig {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		return none
	}
	return SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 10000
	}
}

// raw_statuses checks the assertions of `check` in source order.
fn raw_statuses(source string, config SolverConfig) ![]Status {
	program := generate_partial('raw.v', source, 64)!
	assert program.skipped.all(it.function_name != 'check'), program.skipped.str()
	mut statuses := []Status{}
	for goal in program.obligations.filter(it.function_name == 'check'
		&& it.description.starts_with('assertion')) {
		statuses << check(goal, config)!.status
	}
	return statuses
}

fn test_writes_through_raw_pointers_reach_locals() ! {
	config := raw_config() or { return }
	assert raw_statuses('fn check() {
	mut a := [u8(1), 2]
	mut p := unsafe { &u8(a.data) }
	unsafe {
		p[0] = 9
	}
	assert a.len == 2
	assert a[0] == 1
}', config)! == [Status.proved, .disproved]
	assert raw_statuses('fn check() {
	mut y := u8(3)
	mut k := 4
	p := unsafe { &u8(voidptr(&y)) }
	unsafe {
		*p = 7
	}
	k++
	assert k == 5
	assert y == 3
}', config)! == [Status.proved, .disproved]
	assert raw_statuses('fn check(p &u8, i int) {
	q := unsafe { &u8(voidptr(p)) }
	b := unsafe { *q }
	assert b <= 255
	assert b == 1
}', config)! == [Status.proved, .disproved]
}

fn test_c_values_are_unknown() ! {
	config := raw_config() or { return }
	assert raw_statuses("fn C.puts(&char) int
fn C.open(&char, int) int
fn check() {
	C.puts(c'text')
	mut n := 1
	if C.open(c'file', C.O_RDWR | C.O_CREAT | 1) != C.failed { n = 2 }
	assert n == 1 || n == 2
	assert n == 1
	r := `\\e`
	assert u32(r) == 27
}",
		config)! == [Status.proved, .disproved, .proved]
}

fn test_lock_blocks() ! {
	config := raw_config() or { return }
	assert raw_statuses('struct State {
mut:
	n int
}
struct Server {
mut:
	state shared State
}
fn check(mut s Server) int {
	mut a := [1, 2]
	lock s.state {
		a[0] = 5
		s.state.n = 3
	}
	assert a[0] == 5
	rlock s.state {
		if s.state.n == 3 { return 1 }
	}
	rlock s.state {
		assert s.state.n != 3
	}
	return 0
}',
		config)! == [Status.proved, .disproved]
}

fn test_generic_method_calls() ! {
	config := raw_config() or { return }
	assert raw_statuses('struct Box {
mut:
	n int
}
fn (b Box) size[T](x T) int { return 5 }
fn (mut b Box) reset[T](x T) { b.n = 0 }
fn (b Box) find[T](x T) !int { return error("no") }
fn check(x int) int {
	mut b := Box{n: 4}
	k := x
	s := b.size[int](x)
	assert k == x
	assert s == 5
	f := b.find[int](x) or { -1 }
	assert f == -1
	b.reset[int](x)
	assert b.n == 4
	return s
}',
		config)! == [Status.proved, .disproved, .disproved, .disproved]
}

fn test_fallible_calls_with_several_results() ! {
	config := raw_config() or { return }
	source := 'fn pair(n int) !(int, int) {
	if n < 0 { return error("negative") }
	return n, 1
}
fn grow(mut v []int, n int) ?(int, int) {
	v << n
	return 1, 2
}
'
	assert raw_statuses(source + 'fn check(n int) !int {
	a, b := pair(n)!
	assert a == a
	assert b == 1
	return a
}', config)! == [Status.proved, .disproved]
	assert raw_statuses(source + 'fn check() int {
	mut hits := 0
	for i in 0 .. 3 {
		_, k := pair(i - 1) or {
			hits++
			continue
		}
		_ = k
	}
	assert hits <= 3
	assert hits == 0
	return hits
}', config)! == [Status.proved, .disproved]
	assert raw_statuses(source + 'fn check() {
	mut v := [1]
	a, _ := grow(mut v, 2) or { return }
	_ = a
	assert v.len == 1
}', config)! == [Status.disproved]
	program := generate_partial('raw.v', 'struct Range {
	lo int
	hi int
} invariant lo <= hi
fn check() !(Range, int) { return Range{3, 1}, 1 }
fn first(a []int) !(int, int) { return a[0], 1 }
',
		64)!
	assert program.skipped.len == 0, program.skipped.str()
	for goal in program.obligations {
		assert check(goal, config)!.status != .proved, goal.description
	}
}

fn test_functions_with_type_errors_are_skipped() ! {
	source := 'fn good(x int) int { return x }
fn bad(x int) int {
	return "text"
}
fn caller(x int) int { return bad(x) }
'
	program := generate_sources([
		SourceFile{
			file:        'typed.v'
			module_name: 'main'
			source:      source
			type_errors: [SourceError{
				line:    3
				message: 'cannot use `string` as type `int`'
			}]
		},
	], 64)!
	assert program.skipped.len == 1, program.skipped.str()
	assert program.skipped[0].function_name == 'bad'
	assert program.skipped[0].reason.contains('V type checking reports'), program.skipped[0].reason
}
