module verify

import os

// Calls, constants and values whose type or code the proof does not know.

fn unknown_code_config() ?SolverConfig {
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

// verdicts lists the goals of `check` that are proved and that can fail.
fn verdicts(source string, config SolverConfig) !([]string, []string) {
	program := generate_partial('unknown.v', source, 64)!
	assert !program.skipped.any(it.function_name == 'check'), program.skipped.str()
	mut proved := []string{}
	mut failing := []string{}
	for goal in program.obligations.filter(it.function_name == 'check') {
		if check(goal, config)!.status == .proved {
			proved << goal.description
		} else {
			failing << goal.description
		}
	}
	return proved, failing
}

fn expect(source string, proved []string, failing []string) ! {
	config := unknown_code_config() or { return }
	is_proved, can_fail := verdicts(source, config)!
	for text in proved {
		assert is_proved.any(it.contains(text)), '${text} in ${source}: ${can_fail}'
	}
	assert can_fail.len == failing.len, '${can_fail} in ${source}'
	for text in failing {
		assert can_fail.any(it.contains(text)), '${text} in ${source}: ${can_fail}'
	}
}

fn test_static_methods_are_functions() ! {
	expect('struct Size { w int }
fn Size.square(n int) Size { return Size{n / 0} }
fn check(n int) {
	s := Size.square(4)
	assert s.w == n || s.w != n
	assert s.w == 4
}', [
		's.w == n || s.w != n',
	], ['s.w == 4'])!
	program := generate_partial('static.v', 'struct Size { w int }
fn Size.part(n int, d int) Size { return Size{n / d} }',
		64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert program.obligations.any(it.description.contains('nonzero'))
}

fn test_float_payloads() ! {
	expect('fn half(n int) !f64 {
	if n == 0 { return error("zero") }
	return 0.5
}
fn check(n int) {
	x := half(n) or { 1.0 }
	assert x > 0.25
	assert x < 0.75
}', [
		'x > 0.25',
	], ['x < 0.75'])!
}

fn test_a_constant_of_a_call_has_one_unknown_value() ! {
	expect('const seed = compute()
fn compute() int { return 7 }
fn check() {
	first := seed
	compute()
	assert first == seed
	assert seed == 7
}', [
		'first == seed',
	], ['seed == 7'])!
}

fn test_sizes_in_arithmetic() ! {
	expect('fn check(n u32) {
	if n < 10 {
		x := sizeof(u64) * n + sizeof(u8)
		assert x <= 73
		assert x <= 72
	}
}', [
		'x <= 73',
	], ['x <= 72'])!
	for expression in ['sizeof(u32) << n', '~sizeof(u32)', '(sizeof(u32) * 2) << n'] {
		program := generate_partial('wide.v', 'fn check(n u32) u64 { return u64(${expression}) }',
			64)!
		assert program.skipped.len == 1, expression
	}
}

fn test_lengths_of_nested_arrays() ! {
	source := 'struct Grid {
mut:
	rows [][]int
}
fn check(mut g Grid, h Grid) int {
	mut k := 0
	if g.rows.len > 1 && g.rows[1].len > 2 {
		CODE
		return g.rows[1][2]
	}
	return 0
}'
	expect(source.replace('CODE', 'k = 1'), ['g.rows[1][2]'], [])!
	expect(source.replace('CODE', 'g = h'), ['g.rows[1]'], ['g.rows[1]', 'g.rows[1][2]'])!
	expect(source.replace('CODE', 'g.rows[1] = h.rows[1]'), ['g.rows[1]'], [
		'h.rows[1]',
		'g.rows[1]',
		'g.rows[1][2]',
	])!
}

fn test_methods_of_a_narrowed_value_can_write_what_they_receive() ! {
	source := 'struct Cat { n int }
struct Dog { n int }
type Pet = Cat | Dog
fn (c Cat) keep(items []int, p &int) int { return 1 }
fn check(p Pet) {
	mut items := [7]
	mut x := 7
	other := 7
	if p is Cat {
		r := p.keep(items, &x)
		assert CLAIM
	}
}'
	expect(source.replace('CLAIM', 'other == 7'), ['other == 7'], [])!
	for claim in ['items[0] == 7', 'x == 7', 'r == 1'] {
		expect(source.replace('CLAIM', claim), [], [claim])!
	}
}

fn test_addresses_escape() ! {
	expect('fn C.use(p voidptr)
fn check(n int) {
	mut x := n
	y := n
	p := voidptr(&x)
	C.use(p)
	assert y == n
	assert x == n
}', [
		'y == n',
	], ['x == n'])!
}

fn test_messages_of_assertions_are_checked_where_they_fail() ! {
	expect("fn check(a []int, n int) {
	if a.len > 2 {
		assert n < 3, 'have \${a[1]}'
		assert n < 4, 'have \${a[3]}'
	}
}", [
		'a[1]',
	], ['n < 3'])!
}

fn test_wide_literals_take_the_type_of_the_other_operand() ! {
	expect('fn check(x u64, y i64) {
	mut low := x
	low &= 0xffff_ffff
	assert low <= 0xffffffff
	assert (x & 0x7000000000000000) != 0x7000000000000001
	assert y < 0xffffffff
}', [
		'low <= 0xffffffff',
		'0x7000000000000001',
	], ['y < 0xffffffff'])!
}

fn test_every_instantiation_of_a_compile_time_type_check() ! {
	expect('fn check[T](x T) int {
	mut n := 0
	$if T is int {
		n = 1
	} $else {
		n = 2
	}
	assert n > 0
	assert n == 1
	return n
}
fn use() int { return check("a") }', [
		'n > 0',
	], ['n == 1'])!
}

fn test_a_match_on_an_unmodeled_enum_can_run_any_arm() ! {
	expect('enum Family {
	ip4 = C.AF_INET
	ip6 = C.AF_INET6
}
fn family() Family { return .ip4 }
fn check() {
	r := match family() {
		.ip4 { 1 }
		.ip6 { 2 }
	}
	c := match family() {
		.ip4 { 3 }
		else { 4 }
	}
	assert c >= 3 && c <= 4
	assert r == 1
}', [
		'c >= 3',
	], ['r == 1'])!
}

fn test_loops_over_constants_and_fallible_results() ! {
	expect('const sizes = [3, 4]
fn load() ![]int { return [1] }
fn check() ! {
	mut sum := 0
	for x in sizes { sum += x }
	assert sum == 7
	mut last := 0
	for y in load()! { last = y / 2 }
	assert last == 0
}', [
		'sum == 7',
	], ['last == 0'])!
}

fn test_reads_of_unions_forget_other_fields() ! {
	expect('union Bits {
mut:
	i u32
	f f32
}
fn check(x u32) {
	mut b := Bits{ i: x }
	first := unsafe { b.i }
	b.f = 1.0
	assert unsafe { b.i } == first
}', [], [
		'b.i } == first',
	])!
}

// The programs of these tests once had no failing goal.

fn test_a_mut_parameter_can_be_reached_by_another_pointer() ! {
	source := 'struct Node {
mut:
	x int
	r []int
}
fn check(h []&Node, mut n Node) int {
	if h.len == 0 || n.x <= 0 { return 0 }
	if h[0].x == 0 || h[0].r.len == 0 { return 0 }
	CODE
	return READ
}'
	for code in ['n.x--', 'n = Node{}'] {
		expect(source.replace('CODE', code).replace('READ', '10 / h[0].x'), [], [
			'divisor is nonzero',
		])!
	}
	expect(source.replace('CODE', 'n = Node{}').replace('READ', 'h[0].r[0]'), [], [
		'h[0].r[0]',
	])!
}

fn test_addresses_of_elements_check_their_indexes() ! {
	source := 'struct Point { x int }
struct Grid { pts []Point }
fn check(g &Grid, s Grid, i int, d int) &int {
	return VALUE
}'
	expect(source.replace('VALUE', '&g.pts[i].x'), [], ['g.pts[i]'])!
	expect(source.replace('VALUE', '&s.pts[i].x'), [], ['s.pts[i]'])!
	expect(source.replace('VALUE', '&g.pts[10 / d].x'), [], ['nonzero', 'g.pts[10 / d]'])!
}

fn test_constants_of_sizes_keep_their_c_type() ! {
	program := generate_partial('sizes.v', 'const size = sizeof(u32)
const copy = size
fn check() u64 { return u64(~size) }
fn other() u64 { return u64(~copy) }',
		64)!
	assert program.skipped.len == 2, program.skipped.str()
}

fn test_operands_of_unknown_methods_have_no_order() ! {
	program := generate_partial('order.v', 'struct Counter {
mut:
	n int
}
fn (mut c Counter) clear() int {
	c.n = 0
	return 1
}
struct Cat { n int }
struct Dog { n int }
type Pet = Cat | Dog
fn (c Cat) feed(x int, y int) int { return 1 }
fn check(p Pet, mut c Counter) int {
	if c.n == 0 { return 0 }
	if p is Cat { return p.feed(10 / c.n, c.clear()) }
	return 0
}',
		64)!
	assert program.skipped.any(it.function_name == 'check' && it.reason.contains('evaluation order')), program.skipped.str()
}

fn test_hidden_range_parameters_skip_the_caller() ! {
	for source in [
		'fn check(f fn (int) int) int { return f(11) }',
		'interface Setter { set(p int) int }
struct Level { n int }
fn (l Level) set(p Percent) int { return 1 }
fn check(s Setter) int { return s.set(11) }',
		'fn C.run(f voidptr)
fn check() { C.run(voidptr(half)) }',
	] {
		program := generate_partial('hidden.v', 'type Percent = int in 0 .. 10
fn half(p Percent) int { return int(p) / 2 }
' +
			source, 64)!
		assert program.skipped.any(it.function_name == 'check'), source
	}
}

fn test_expanded_calls_do_not_share_a_compile_time_type_check() ! {
	source := 'fn kind[T](x T) int { $if T is int { return 1 } $else { return 2 } }
fn check() { assert kind[int](1) == kind[u8](1) }'
	expect(source, [], ['kind[int](1) == kind[u8](1)'])!
	expect('fn check[T](x T) {
	mut n := 0
	$if is_T_int ? { n++ }
	$if T is int { n++ }
	assert n != 1
	assert n <= 2
}',
		['n <= 2'], ['n != 1'])!
}

fn test_constants_can_be_read_before_they_are_initialized() ! {
	// V does not order `first` after `items`: the read is behind a function value or
	// an interface method.
	for source in [
		'const first = apply(last)
fn apply(f fn () int) int { return f() }
fn last() int { return items[2] }',
		'const first = apply(fn () int { return last() })
fn apply(f fn () int) int { return f() }
fn last() int { return inner() }
fn inner() int { return items[2] }',
		'struct Hook { run fn () int = last }
const first = start(Hook{})
fn start(h Hook) int { return h.run() }
fn last() int { return items[2] }',
		'interface Named { name() int }
struct Dog {}
fn (d Dog) name() int { return items[2] }
fn describe(n Named) int { return n.name() }
const first = describe(Dog{})',
	] {
		program := generate_partial('early.v', '${source}\nconst items = [4, 5, 6]', 64)!
		assert program.skipped.any(it.reason.contains('can read `items` before')), source
		assert !program.obligations.any(it.description.contains('items[2]')), source
	}
	// Direct calls are ordered, and a literal needs no code.
	program := generate_partial('ordered.v', 'const first = last() + apply(limit)
const items = [4, 5, 6]
const size = 2 * 4
fn apply(f fn () int) int { return f() }
fn last() int { return items[2] }
fn limit() int { return size }',
		64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert program.obligations.any(it.description.contains('items[2]'))
}
