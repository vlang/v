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

fn test_audited_raw_memory_programs_are_not_proved() ! {
	config := raw_config() or { return }
	for label, body in {
		'clone of a written array': 'fn check() {
	mut a := [1, 2, 3]
	p := unsafe { &int(a.data) }
	b := a.clone()
	unsafe { *p = 3 }
	assert a[0] == b[0]
}'
		'index around a call':      'struct P {
mut:
	x int
}
fn zero(mut p P) int {
	p.x = 0
	return 1
}
fn check(v voidptr) {
	mut x := P{5}
	p := unsafe { &int(v) }
	unsafe { p[10 / x.x] = zero(mut x) }
}'
		'address of a reference':   'struct P {
mut:
	x int
}
fn check() {
	mut x := P{1}
	mut y := P{2}
	mut r := &x
	unsafe {
		pp := &&P(voidptr(&r))
		*pp = &y
	}
	assert r.x == x.x
}'
	} {
		program := generate_partial('raw.v', body, 64)!
		if program.skipped.any(it.function_name == 'check') { continue }
		mut proved := true
		for goal in program.obligations.filter(it.function_name == 'check') {
			if check(goal, config)!.status != .proved { proved = false }
		}
		assert !proved, label
	}
	// A clone keeps the contents.
	assert raw_statuses('fn check() {
	mut a := [1, 2, 3]
	b := a.clone()
	a[0] = 9
	assert b[0] == 1
	assert b[2] == a[2]
	assert b[0] == a[0]
}',
		config)! == [Status.proved, .proved, .disproved]
}

fn test_constant_arrays_that_code_can_write_have_unknown_contents() ! {
	config := raw_config() or { return }
	for label, use in {
		'field':   'mut s := Table{items: values}
	if s.items.len > 0 { s.items[0] = 9 }'
		'pointer': 'unsafe {
		p := &int(values.data)
		*p = 9
	}'
		'address': 'unsafe {
		p := &values[0]
		*p = 9
	}'
		'local':   'a := values
	mut s := Table{items: a}
	if s.items.len > 0 { s.items[0] = 9 }'
	} {
		assert raw_statuses('const values = [1, 2, 3]
struct Table {
mut:
	items []int
}
fn write() {
	${use}
}
fn check() {
	write()
	assert values.len == 3
	assert values[0] == 1
}',
			config)! == [Status.proved, .disproved], label
	}
	assert raw_statuses('const values = [1, 2, 3]
fn sum() int {
	mut total := 0
	for v in values { total += v }
	return if 2 in values { total } else { values[0] + values.len }
}
fn check() {
	assert values[0] == 1
	copy := values.clone()
	assert copy[2] == 3
}',
		config)! == [Status.proved, .proved]
}

fn test_postconditions_read_parameters_on_exit() ! {
	config := raw_config() or { return }
	statuses := fn [config] (source string) ![]Status {
		program := generate_partial('exit.v', source, 64)!
		assert program.skipped.len == 0, program.skipped.str()
		mut result := []Status{}
		for goal in program.obligations.filter(it.description.starts_with('postcondition')) {
			result << check(goal, config)!.status
		}
		return result
	}
	assert statuses('struct Table {
mut:
	items []int
}
fn written(a []int) int
	requires
		a.len == 2
	ensures
		result == a[0]
		a.len == 2
{
	x := a[0]
	mut s := Table{items: a}
	if s.items.len > 0 { s.items[0] = 9 }
	return x
}
fn read(a []int) int
	requires
		a.len == 2
	ensures
		result == a[0]
{
	return a[0]
}
')! == [Status.disproved, .proved, .proved]
}

fn test_a_callee_beyond_the_budget_is_described_by_its_signature() ! {
	config := raw_config() or { return }
	assert raw_statuses('fn digits(s string) !int {
	mut n := 0
	for i in 0 .. s.len {
		if s[i] == 45 { return error("bad") }
		n = i
	}
	return n
}
fn check(s string) {
	for i in 0 .. 3 {
		n := digits(s) or { -1 }
		assert n >= -1 || n < 0
		assert n == -1
		_ = i
	}
}',
		config)!.filter(it == .proved).len == 3
}

fn test_operands_do_not_rely_on_each_other() ! {
	config := raw_config() or { return }
	for label, use in {
		'argument':   'z := two(needs(n), 10 / n)'
		'operand':    'z := needs(n) + 10 / n'
		'store':      'mut a := [1, 2]
	a[needs(n) & 1] = 10 / n
	z := a.len'
		'literal':    'p := Pair{b: needs(n), a: 10 / n}
	z := p.a'
		'membership': 'z := if needs(n) in [10 / n] { 1 } else { 2 }'
		'slice':      'a := [1, 2, 3]
	z := a[needs(n) & 1..3 - 1 / n].len'
	} {
		program := generate_partial('operands.v', 'struct Pair {
	a int
	b int
}
fn needs(n int) int
	ensures
		result == n && n != 0
{
	if n == 0 { panic("zero") }
	return n
}
fn two(a int, b int) int { return a }
fn check(n int) int {
	${use}
	return z
}',
			64)!
		assert program.skipped.all(it.function_name != 'check'), '${label}: ${program.skipped}'
		divisors := program.obligations.filter(it.function_name == 'check'
			&& it.description.contains('divisor'))
		assert divisors.len == 1, label
		assert check(divisors[0], config)!.status != .proved, label
	}
}

fn test_values_of_conditions_and_fields_of_globals() ! {
	config := raw_config() or { return }
	assert raw_statuses('fn check(x f64, c bool) {
	y := if x > 1.0 { x } else { 1.0 }
	assert y >= 1.0
	assert y == 1.0
}',
		config)! == [Status.proved, .disproved]
	assert raw_statuses('struct State { mut: n int }
__global g_state = State{n: 1}
fn change() { g_state.n = 9 }
fn check() {
	a := g_state.n
	change()
	assert a == a
	assert g_state.n == a
}',
		config)! == [Status.proved, .disproved]
}
