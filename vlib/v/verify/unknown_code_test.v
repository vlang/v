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

// expect_unproved requires that one goal of `check` about its evaluation order or about
// `text` can fail.
fn expect_unproved(source string, text string) ! {
	program := generate_partial('unordered.v', source, 64)!
	assert !program.skipped.any(it.function_name == 'check'), program.skipped.str()
	config := unknown_code_config() or { return }
	mut unproved := 0
	for goal in program.obligations.filter(it.function_name == 'check'
		&& (it.description.contains(text) || it.description.contains('evaluation order'))) {
		if check(goal, config)!.status != .proved { unproved++ }
	}
	assert unproved > 0, source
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
	expect_unproved('struct Counter {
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
		'nonzero')!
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
		goals := program.obligations.filter(it.description.contains('items[2]'))
		assert goals.len > 0, source
		if config := unknown_code_config() {
			for goal in goals {
				assert check(goal, config)!.status != .proved, source
			}
		}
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

// Code whose meaning is chosen at compile time, recursion without a measure and
// branches that leave a value.

fn test_loops_over_metadata_check_one_arbitrary_member() ! {
	expect('fn check[T](x T, d int) int {
	mut kind := 0
	$for field in T.fields {
		assert field.name.len >= 0
		$if field.typ is string {
			kind = 1
		} $else {
			assert kind == 0
		}
		kind = kind / d
	}
	assert kind == 0
	return kind
}
fn main() { check("a", 1) }', [
		'field.name.len >= 0',
	], ['kind == 0', 'divisor is nonzero', 'kind == 0'])!
}

fn test_loop_jumps_out_of_a_metadata_loop_are_skipped() ! {
	program := generate_partial('jump.v', 'fn check[T](x T) int {
	for i in 0 .. 3 {
		$for field in T.fields {
			if i == 1 { continue }
		}
	}
	return 0
}
fn main() { check("a") }',
		64)!
	assert program.skipped.any(it.reason.contains('loop jumps out of a `$for`')), program.skipped.str()
}

fn test_fields_named_at_compile_time_are_unknown() ! {
	expect('fn check[T](x T, s string) T {
	mut out := $zero(T)
	$for field in T.fields {
		$if field.name == "id" && field.typ is $int {
			out.$(field.name) = s.len
		} $else $if field.is_embed {
			_ := field.attrs.len
		} $else {
			assert s.len == 0
		}
	}
	return out
}
struct Id { id int }
fn main() { check(Id{}, "a") }', [], [
		's.len == 0',
	])!
}

fn test_compile_time_questions_about_a_type_have_one_answer() ! {
	expect('fn check[T](x T) {
	mut kind := 0
	$if T is $int { kind = 1 } $else { kind = 2 }
	$if T is $int { assert kind == 1 }
	$if T !is $int { assert kind == 2 }
	$if T is $float { assert kind == 9 }
	$if T in [string, int] { kind = 3 }
	$if T !in [string, int] { assert kind < 3 }
}
fn main() { check("a") }', [
		'kind == 1',
		'kind == 2',
		'kind < 3',
	], ['kind == 9'])!
}

fn test_variables_of_one_name_can_have_two_types() ! {
	expect('fn check(c bool) {
	mut kind := 0
	if c {
		a := 1
		_ := a
		$if a is int { kind = 1 }
	}
	if c {
		a := "x"
		_ := a
		$if a is int { kind = 5 } $else { assert kind == 0 }
	}
}', [], [
		'kind == 0',
	])!
}

fn test_a_selected_compile_error_is_no_program() ! {
	expect('fn check[T](x T) int {
	$if T is string { return 1 } $else { $compile_error("only strings") }
	assert false
	return 0
}
fn main() { check("a") }', [
		'assert false',
	], [])!
}

fn test_defines_have_any_value_of_their_type() ! {
	expect('const depth = $d("depth", 10)
fn check() int {
	n := $d("size", 10)
	name := $d("name", "abc")
	assert name.len >= 0
	assert depth == depth
	assert name.len == 3
	assert depth == 10
	return 100 / n
}', [
		'name.len >= 0',
		'depth == depth',
	], ['name.len == 3', 'depth == 10', 'divisor is nonzero'])!
	program := generate_partial('length.v', 'const depth = $d("depth", 2)
fn check() int {
	a := [depth]int{}
	return a[1]
}',
		64)!
	assert program.skipped.any(it.function_name == 'check'), program.skipped.str()
}

fn test_recursion_without_a_measure_uses_the_signature() ! {
	expect('struct Node {
	last bool
	next &Node = unsafe { nil }
}
fn check(n &Node) int {
	if n.last { return 0 }
	rest := check(n.next)
	assert rest == rest
	assert rest >= 0
	return 1
}', [
		'rest == rest',
	], ['rest >= 0'])!
	expect('fn check(s string) bool {
	if s.len == 0 { return true }
	r := other(s)
	assert r
	return r
}
fn other(s string) bool { return check(s) }', [], [
		'assert r',
	])!
	// An induction hypothesis still needs a measure.
	program := generate_partial('contract.v', '@[requires: s.len > 0]
fn check(s string) bool { return check(s) }',
		64)!
	assert program.skipped.len == 1, program.skipped.str()
}

fn test_branches_that_leave_have_no_value() ! {
	expect('fn check(n int) !int {
	x := if n > 5 { n } else { return error("small") }
	assert x > 5
	y := match n {
		6 { 1 }
		7 { return 2 }
		8 { panic("eight") }
		else { 3 }
	}
	assert n != 7 && n != 8
	assert y == 3
	return x / (n - 9)
}', [
		'x > 5',
		'n != 7 && n != 8',
	], ['y == 3', 'divisor is nonzero'])!
}

fn test_guards_of_values() ! {
	expect('fn find(n int) ?int {
	if n > 3 { return n }
	return none
}
fn check(n int) ?int {
	x := if y := find(n) { y } else { 7 }
	assert x > 3
	assert x == 7
	z := if y := find(n) { y } else { return none }
	assert n > 3
	return z
}', [
		'x > 3',
		'n > 3',
	], ['x == 7'])!
}

fn test_type_assertions_can_panic() ! {
	expect('type Any = int | string
fn check(a Any) int {
	n := a as int
	s := a as string
	assert s.len >= 0
	assert s.len == n
	return n
}', [
		's.len >= 0',
	], ['`a as int` holds', '`a as string` holds', 's.len == n'])!
}

fn test_maps_of_other_values_are_unknown() ! {
	expect('fn check(k string) {
	mut m := map[string]string{}
	assert m.len >= 0
	m[k] = "a"
	assert m.len == 1
	assert m[k] == "a"
}', [
		'm.len >= 0',
	], ['m.len == 1', 'm[k] =='])!
}

fn test_generic_and_local_calls_forward_failures() ! {
	expect('fn load[T](x T) !T { return x }
fn run(callback fn () !int) !int { return callback() }
fn check[T](x T) !T {
	assert false
	return load[T](x)
}
fn main() { check(1) or {} }', [], [
		'assert false',
	])!
	program := generate_partial('forward.v', 'fn run(callback fn () !int) !int { return callback() }',
		64)!
	assert program.skipped.len == 0, program.skipped.str()
}

fn test_calls_that_a_build_can_leave_out() ! {
	expect('@[if trace ?]
fn note(mut n []int) { n << 1 }
fn check() {
	mut items := [1]
	note(mut items)
	assert items.len >= 0
	assert items.len == 1
	assert items.len == 2
}', [
		'items.len >= 0',
	], ['items.len == 1', 'items.len == 2'])!
}

fn test_writes_to_fields_of_elements() ! {
	expect('struct Node { mut: left int }
struct Tree { mut: nodes []Node }
fn check(mut t Tree, i int) {
	t.nodes[i].left = 3
	assert t.nodes[i].left == 3
}', [], [
		'index',
		'index',
		'.left == 3',
	])!
}

fn test_lengths_named_by_constants() ! {
	expect('const size = 4
fn check(i int) int {
	a := [size]int{}
	assert a.len == 4
	assert a[3] == 0
	return a[i]
}', [
		'a.len == 4',
		'a[3] == 0',
	], ['index'])!
}

fn test_constants_that_are_not_evaluated_are_unknown() ! {
	expect('const selected = match 1 {
	1 { 10 }
	else { 20 }
}
fn check() {
	assert selected == 10
	assert selected == 20
}', [], [
		'selected == 10',
		'selected == 20',
	])!
}

fn test_arguments_of_calls_that_a_build_can_leave_out() ! {
	expect('@[if trace ?]
fn note(n int) {}
fn check(d int) int {
	mut x := d
	note(unsafe { x = 3
		x })
	assert x == 3 || x == d
	return 10 / x
}', [
		'x == 3 || x == d',
	], ['divisor is nonzero'])!
}

fn test_bodies_over_elements_can_run_zero_times() ! {
	expect('fn check(a []int, n int) int {
	x := a.any(it > if n != 0 { 0 } else { return 5 })
	assert x || !x
	return 10 / n
}', [
		'x || !x',
	], ['divisor is nonzero'])!
}

fn test_assignments_in_operands_are_not_dropped() ! {
	for body in [
		'z := s in ["a", unsafe { x = 0\n "q" }]\n _ := z',
		'z := []string{len: 3, init: unsafe { x = 0\n "a" }}\n _ := z',
		'z := spawn work(unsafe { x = 0\n x })\n _ := z.wait()',
	] {
		source := 'fn work(n int) int { return n }
fn check(s string) int {
	mut x := 1
	${body}
	return 10 / x
}'
		program := generate_partial('operands.v', source, 64)!
		if !program.skipped.any(it.function_name == 'check') { expect_unproved(source, 'nonzero')! }
	}
}

fn test_defaults_of_an_unknown_type_are_unseen_code() ! {
	program := generate_partial('defaults.v', 'struct Def { x int }
fn pick(a int, d Def) int
	ensures result == a
{ return a }
fn check() {
	mut n := 1
	p := unsafe { &n }
	y := pick(n, $zero(Def))
	assert y == 1
	_ := p
}',
		64)!
	config := unknown_code_config() or { return }
	for goal in program.obligations.filter(it.function_name == 'check') {
		assert check(goal, config)!.status != .proved, goal.description
	}
}

fn test_mut_parameters_can_name_the_same_memory() ! {
	expect('fn check(mut a []int, mut b []int) {
	if a.len == 0 || b.len == 0 { return }
	a[0] = 1
	n := b.len
	b[0] = 2
	assert b.len == n
	assert a[0] == 1
}', ['b.len == n'], ['a[0] == 1'])!
	expect('fn check(mut a []int, mut b []int) {
	n := b.len
	a << 1
	assert b.len == n
}', []string{}, ['sequence length', 'b.len == n'])!
	expect('struct P { mut: x int y int }
fn check(mut a P, mut b P) {
	a.x = 1
	b.x = 2
	assert a.x == 1
}', []string{}, ['a.x == 1'])!
	expect('struct P { mut: x int y int }
fn check(mut a P, b &P) {
	y := b.x
	a.x = 1
	assert b.x == y
}', []string{}, ['b.x == y'])!
}

fn test_writes_through_a_mutable_view_reach_the_array() ! {
	expect('fn check() {
	mut a := [1, 2, 3, 4]
	mut v := unsafe { a[1..3] }
	assert v.len == 2
	a[1] = 9
	assert v[0] == 2
}', ['v.len == 2'], ['v[0] == 2'])!
	expect('fn check(mut a []int) {
	if a.len < 4 { return }
	a[1] = 5
	mut v := unsafe { a[1..3] }
	v[0] = 6
	assert a.len >= 4
	assert a[1] == 5
}', ['a.len >= 4'], ['a[1] == 5'])!
	// Only the second iteration writes through the view.
	expect('fn check() {
	mut a := [1, 2, 3, 4]
	mut v := [5]
	for _ in 0 .. 2 {
		v[0] = 7
		assert a[0] == 1
		v = unsafe { a[..] }
		if v.len == 0 { return }
	}
}', []string{}, ['a[0] == 1'])!
}

fn test_mutable_places_are_forgotten() ! {
	expect('fn fill(mut b []int) { if b.len > 0 { b[0] = 3 } }
fn check() {
	mut a := [1, 2, 3]
	fill(mut a[1..])
	assert a.len == 3
	assert a[1] == 2
}', ['a.len == 3'], ['a[1] == 2'])!
	expect('fn check(s string) {
	mut r := s.clone()
	if r.len > 0 {
		y := r[0]
		unsafe { r.str[0] = 1 }
		assert r[0] == y
	}
}', []string{}, ['r[0] == y'])!
	expect('fn check(p &int, q &int, x int) {
	y := *q
	unsafe { *p = x }
	assert *q == y
}', []string{}, ['*q == y'])!
}

fn test_nested_fields_are_assigned() ! {
	expect('struct P { mut: x int y int }
struct R { mut: min P max P }
fn check(p P) {
	mut r := R{}
	r.min.x = 5
	r.max.x = 7
	r.min.x += 2
	assert r.min.x == 7
	assert r.max.x == 7
	r.max = p
	assert r.max.y == p.y
	assert r.min.y == 1
}', ['r.min.x == 7', 'r.max.x == 7', 'r.max.y == p.y'], ['r.min.y == 1'])!
	expect('fn check(mut b []u8, n int) {
	if n < 0 || n > b.len { return }
	unsafe { b.len = n }
	assert b.len == n
}', ['b.len == n'], []string{})!
}

fn test_a_defer_runs_at_the_end_of_its_block() ! {
	expect('fn check(c bool) {
	mut x := 1
	if c {
		defer { x = 5 }
		x = 2
		assert x == 2
	}
	assert !c || x == 5
	assert x == 2
}', ['assert x == 2', '!c || x == 5'], ['assert x == 2'])!
	expect('fn check(c bool) {
	mut x := 1
	for _ in 0 .. 2 {
		defer { x = 0 }
		x = 2
		if c { x = 3 }
	}
	assert x == 0
	assert x == 3
}', ['x == 0'], ['x == 3'])!
}

fn test_function_literals_are_checked_where_they_are_written() ! {
	expect('fn takes(f fn (int) int) int { return f(3) }
fn check(k int) {
	f := fn [k] (a int) int {
		if a > 0 && a < 10 { assert a + 1 > 1 }
		assert k == 2
		return 0
	}
	takes(f)
}', ['a + 1 > 1'], ['k == 2'])!
	expect('fn takes(f fn (int) int) int { return f(3) }
fn check() {
	mut s := [0, 0, 0]
	f := fn [mut s] (a int) int {
		if s.len > 0 { s[0] = 3 }
		return a / a
	}
	takes(f)
	assert s.len == 3
	assert s[0] == 0
}', ['s.len == 3'], ['divisor is nonzero', 's[0] == 0'])!
}

fn test_option_guards_without_a_name_and_with_mut() ! {
	expect('fn maybe(x int) ?int { if x > 2 { return x } return none }
fn check(x int) {
	z := if _ := maybe(x) { 1 } else { 2 }
	assert z > 0
	if mut y := maybe(x) {
		y = 4
		assert y == 4
	}
	assert z == 1
}', ['z > 0', 'y == 4'], ['z == 1'])!
	expect('fn check(a []int, i int) {
	x := a[i] or { 0 }
	assert x == x
	assert x == 0
}', ['x == x'], ['x == 0'])!
}

fn test_stored_integers_and_literals_convert_as_in_c() ! {
	expect('fn check(n u64, m i32) {
	mut a := [i64(1), 2]
	a[0] = n
	assert a[1] == 2
	assert a[0] >= 0
	mut b := [u64(1)]
	b[0] = m
	assert m < 0 || b[0] <= 2147483647
	assert b[0] < 2147483647
}', ['a[1] == 2', 'm < 0 || b[0] <= 2147483647'], ['a[0] >= 0', 'assert b[0] < 2147483647'])!
	expect('fn check(n int) f32
	ensures result == f32(n)
	ensures f64(result) == f64(n)
{ return n }', ['result == f32(n)'], ['f64(result) == f64(n)'])!
	expect('fn check() f32
	ensures result == f32(0.1)
	ensures f64(result) == 0.1
{ return 0.1 }', ['result == f32(0.1)'], ['f64(result) == 0.1'])!
	expect('fn check(x f32, y f64) {
	assert x <= x || x != x
	assert x == y
}', ['x <= x || x != x'], ['x == y'])!
}

fn test_match_patterns_can_be_constants() ! {
	expect('const limit = u8(3)
fn check(x u8) {
	r := match x { limit { 5 } u8(4) { 8 } else { 9 } }
	assert x != 3 || r == 5
	assert r != 9
}', ['x != 3 || r == 5'], ['r != 9'])!
}

fn test_an_inner_element_is_not_the_outer_one() ! {
	expect('struct In { n int }
fn check(a []In, b []In) bool {
	return a.any(it.n != 0 && b.any(10 / it.n > 0))
}',
		[]string{}, ['divisor is nonzero'])!
	expect('struct In { n int }
fn check(a []In) bool {
	return a.any(it.n != 0 && 10 / it.n > 0)
}', ['divisor is nonzero'],
		[]string{})!
}

fn test_mixed_signs_of_wide_integers_are_not_guessed() ! {
	for op in ['+', '-', '*', '/', '^'] {
		expect_unproved('fn check(u u32, n int) int {
	x := u ${op} n
	return 10 / int(x)
}', 'divisor')!
	}
}

fn test_a_callee_can_give_a_mut_array_another_buffer() ! {
	for callee in ['b = unsafe { a }', 'p := &b\n unsafe { *p = a }', 'inner(a, mut b)'] {
		expect('fn inner(a []int, mut b []int) { b = unsafe { a } }
fn share(a []int, mut b []int) { ${callee} }
fn check() {
	mut a := [1, 2, 3]
	mut b := [0]
	share(a, mut b)
	a[0] = 5
	if b.len > 0 { b[0] = 0 }
	assert a.len == 3
	assert a[0] == 5
}',
			['a.len == 3'], ['a[0] == 5'])!
	}
	expect('fn share(a []int, mut b []int) { b = unsafe { a } }
fn check() {
	mut a := [1, 2, 3]
	mut b := [0]
	f := share
	f(a, mut b)
	a[0] = 5
	if b.len > 0 { b[0] = 0 }
	assert a[0] == 5
}', []string{},
		// `f` could also take `p &[]int`, which can shorten `a`.
		['element index is in bounds', 'a[0] == 5'])!
	// Element writes and appends add no name for a buffer.
	expect('fn fill(n int, mut b []int) {
	if b.len > 0 { b[0] = n }
	b << n
	b = []int{}
}
fn check() {
	mut b := [0]
	mut c := [1]
	fill(2, mut b)
	c[0] = 5
	if b.len > 0 { b[0] = 0 }
	assert c[0] == 5
}', [
		'c[0] == 5',
	], []string{})!
}

fn test_postconditions_describe_what_the_callee_wrote() ! {
	expect('fn first(a []int) int
	requires a.len == 2
	ensures result == a[0]
{
	mut c := unsafe { a }
	c[0] = 0
	return a[0]
}
fn check() {
	a := [1, 2]
	x := first(a)
	assert x == 1
}',
		[]string{}, ['x == 1'])!
}

fn test_a_nested_defer_can_break_the_range_of_a_result() ! {
	expect('type Pos = int in 1..100
fn mk(n int) []Pos {
	mut a := []Pos{len: 1, init: 1}
	p := &int(a.data)
	if n > 0 {
		defer { unsafe { p[0] = 0 } }
		return a
	}
	return a
}
fn check() {
	a := mk(1)
	if a.len > 0 { assert int(a[0]) > 0 }
}',
		[]string{}, ['int(a[0]) > 0'])!
}

fn test_a_captured_reference_keeps_its_target() ! {
	expect('struct Cell { mut: v int }
fn show(x int) { _ := x }
fn check(c bool) {
	mut p := Cell{ v: 1 }
	q := &p
	f := fn [q] () { show(q.v) }
	if c { f() }
	assert c || p.v == 1
	assert p.v == 1
}',
		['c || p.v == 1'], ['assert p.v == 1'])!
}

const ordered_operands = 'struct P { mut: x int }
fn needs(n int) int
	requires n != 0
{
	return 10 / n
}
fn accept(n int) int {
	if n == 5 { panic("five") }
	return n
}
fn bump(mut p P) int { p.x = 0 return 1 }
'

fn test_goals_of_an_operand_hold_for_one_evaluation_order() ! {
	// C can call `bump` before it reads `p.x`.
	for body in ['return needs(p.x) & bump(mut p)', 'return 10 / p.x & bump(mut p)',
		'return if p.x > 0 { 10 / n } else { 1 } & bump(mut p)'] {
		text := if body.contains('needs') { 'precondition' } else { 'nonzero' }
		expect_unproved('${ordered_operands}fn check(n int) int {\n	mut p := P{ x: 5 }\n	${body}\n}',
			text)!
	}
	// `n / 2` reads nothing that `bump` changes.
	expect('${ordered_operands}fn check(n int) {
	mut p := P{ x: 5 }
	r := (n / 2) & bump(mut p)
	assert p.x == 5
	assert r == 1
}',
		['divisor is nonzero'], ['p.x == 5', 'r == 1'])!
	// `accept` returned for the value that `p.x` had then.
	expect('${ordered_operands}fn check() {
	mut p := P{ x: 4 }
	r := accept(p.x) & bump(mut p)
	assert r == 0
}',
		[]string{}, ['r == 0'])!
}

fn test_a_range_from_a_literal_has_the_type_of_the_last_bound() ! {
	expect('fn check() {
	n := u8(10)
	for i in 0 .. n {
		x := i + 255
		_ := 10 / int(x)
	}
}',
		[]string{}, ['divisor is nonzero', 'addition does not overflow'])!
	// The C variable is an `int`, so `~i` is negative.
	expect('fn check(n u32) {
	for i in 0 .. n { assert ~i > 100 || i > 100 }
}',
		[]string{}, ['~i > 100'])!
	expect('const low = 0
const high = 9
fn check() {
	for i in low .. high { assert ~i < 0 }
}',
		['~i < 0'], []string{})!
}

fn test_the_address_of_a_constant_struct_is_unsupported() ! {
	for body in ['clear(&st.n)', 'mut p := unsafe { &st }\n	p.n = 0', 'clear(&st.xs[0])'] {
		program := generate_partial('constant.v', 'struct S { mut: n int xs []int }
const st = S{ n: 3, xs: [1] }
fn clear(p &int) { unsafe { *p = 0 } }
fn check() int {
	${body}
	return 10 / st.n
}',
			64)!
		assert !program.obligations.any(it.function_name == 'check'), body
	}
}

fn test_array_literals_run_before_the_fields_of_a_struct() ! {
	expect('struct P { mut: n int }
struct Q { n int xs []int }
fn zero(mut p P) int { p.n = 0 return 1 }
fn check() {
	mut p := P{ n: 1 }
	q := Q{ n: p.n, xs: [zero(mut p)] }
	assert q.n == 1
}',
		[]string{}, ['q.n == 1'])!
	for body in ['q := Q{ n: 10 / p.n, xs: [zero(mut p)] }\n	_ = q',
		"s := '\${10 / p.n} \${[zero(mut p)]}'\n	_ = s",
		'm := { 1: 10 / p.n, 2: [zero(mut p)][0] }\n	_ = m'] {
		expect_unproved('struct P { mut: n int }
struct Q { n int xs []int }
fn zero(mut p P) int { p.n = 0 return 1 }
fn check() {
	mut p := P{ n: 1 }
	${body}
}',
			'nonzero')!
	}
}

fn test_ranges_have_the_type_of_the_first_bound() ! {
	expect('fn check(n u32) {
	for i in 0 .. n {
		assert i >= 0 && i < n
		assert i < 5
	}
}',
		['range bounds fit in the type of the loop variable: n', 'i >= 0'], ['i < 5'])!
	expect('fn check(lo i8) {
	for i in lo .. 100 {
		assert i >= lo && i < 100
		assert i < 99
	}
}',
		['i >= lo'], ['i < 99'])!
	expect('fn check(m u32, n int) {
	for i in m .. n { _ = i }
}', []string{}, ['range bounds fit'])!
	expect('fn check(n u32) {
	mut last := u32(0)
	for i in u32(0) .. n { last = i }
	assert last == 0
}',
		[]string{}, ['last == 0'])!
}

fn test_loops_over_unmodeled_values() ! {
	expect('struct Item { mut: n int }
fn check(m map[string]Item, items []Item) {
	mut n := 0
	for k in m.keys() { n = k.len }
	for i, x in items { n = if x.n > i { i } else { 0 } }
	assert n >= 0
	assert n == 0
}',
		[]string{}, ['n >= 0', 'n == 0'])!
	expect('struct Item { mut: n int }
fn check(mut items []Item) {
	if items.len == 0 { return }
	items[0].n = 5
	for mut item in items { item.n = 0 }
	assert items[0].n == 5
}',
		['element index is in bounds'], ['element index is in bounds', 'items[0].n == 5'])!
	// The body changes the length that the bound reads.
	expect('fn check() {
	mut xs := [1]
	for i in 0 .. xs.len {
		if xs.len < 3 { xs << i }
	}
	assert xs.len == 3
	assert xs.len == 1
}',
		['xs.len == 3'], ['xs.len == 1'])!
	expect('struct Item { mut: n int }
fn check(mut items []Item) {
	k := 3
	for mut item in items { item = Item{ n: 1 } }
	assert k == 3
	assert items[0].n == 0
}',
		['k == 3'], ['items[0]', 'items[0].n == 0'])!
}

fn test_endless_and_waiting_loops() ! {
	expect('fn check(n int) {
	for { _ := 10 / n }
	assert false
}', ['false'], [
		'divisor is nonzero',
	])!
	expect('fn C.ready() int
fn check() {
	for C.ready() == 0 {}
	assert false
}', []string{}, [
		'false',
	])!
}

fn test_updates_of_places() ! {
	expect('fn check(mut c []int) {
	if c.len > 1 && c[1] < 100 {
		b := c[1]
		c[1]++
		assert c[1] == b + 1
		assert c[1] == b
	}
}',
		['c[1] == b + 1'], ['c[1] == b'])!
	expect('fn check() {
	mut d := map[string]int{}
	d["a"]++
	d["a"]++
	assert d["a"] == 2
	assert d["a"] == 1
}',
		['d["a"] == 2'], ['d["a"] == 1'])!
	expect('fn check() {
	mut a := [[1], [2]]
	a[0] << 3
	assert a.len == 2
	a[2] << 3
}', ['a.len == 2'], [
		'element index is in bounds: a[2]',
	])!
	expect('@[flag]
enum Fl { a b c }
fn check() {
	mut f := Fl.a
	f.set(.b)
	assert f.has(.a) && f.has(.b)
	f.clear(.a)
	assert !f.has(.a)
	f.toggle(.c)
	assert f.has(.c)
	assert f.has(.a)
}',
		['f.has(.a) && f.has(.b)', '!f.has(.a)', 'f.has(.c)'], ['f.has(.a)'])!
}

fn test_shifted_literals_take_the_type_of_the_other_operand() ! {
	expect('fn check(n u32, m u32) {
	i := n % 31
	a := m & (1 << i)
	b := m & ~(1 << i)
	assert a | b == m
	assert a == 0
}',
		['a | b == m'], ['a == 0'])!
	expect('fn check(n int) {
	x := 1 << n
	_ = x
}', []string{}, ['shifted literal fits'])!
}

fn test_slices_that_are_clipped() ! {
	expect('fn check(s string, a []int, i int) {
	t := s#[..i]
	b := a#[1..i]
	assert t.len <= s.len && b.len <= a.len
	assert b.len > 0
}',
		['t.len <= s.len && b.len <= a.len'], ['b.len > 0'])!
}

fn test_channels_of_a_struct_run_other_code() ! {
	expect('struct Box { mut: n int }
struct Chan { c chan int }
fn check(c Chan, mut o Box) {
	n := o.n
	c.c <- 5
	_ := <-c.c
	assert o.n == n
}',
		[]string{}, ['o.n == n'])!
}

fn test_match_true_and_constant_patterns() ! {
	expect('fn check(a int, b int) int {
	return match true {
		a < b { 1 }
		a == b { 2 }
		else {
			assert a > b
			assert a == 7
			3
		}
	}
}',
		['a > b'], ['a == 7'])!
}

fn test_literals_of_unmodeled_values() ! {
	expect('fn check(a int, k string) {
	m := { "a": [a], "b": [1, 2] }
	assert m.len == 7
	n := { k: 1, "x": 2 }
	assert n.len == 2
}',
		[]string{}, ['m.len == 7', 'n.len == 2'])!
	expect('struct V2 { x int y int }
fn check(a V2) {
	b := V2{ x: 1, y: a.y }
	assert b.x == 1
	assert a == b
}',
		['b.x == 1'], ['a == b'])!
	expect('const tab = [1, 2, 3]
fn C.usep(p &int)
fn check(i int) {
	C.usep(&tab[1])
	C.usep(&tab[i])
}',
		['tab[1]'], ['tab[i]'])!
}

fn test_calls_of_functions_that_are_not_loaded() ! {
	expect('fn check(n int) {
	mut a := [1, 2]
	b := hidden(n)
	c, d := hidden(n)
	assert a.len == 2
	assert c == d
}',
		['a.len == 2'], ['c == d'])!
	expect('struct P { mut: x int }
fn check(mut p P) {
	p.x = 3
	hidden(mut p)
	assert p.x == 3
}',
		[]string{}, ['p.x == 3'])!
}

fn test_flag_enums_start_at_zero() ! {
	expect('@[flag]
enum Show { name version }
fn check() {
	mut s := Show.zero()
	assert s == Show.zero()
	s.set(.name)
	assert s != Show.zero()
	assert s == Show.version
}',
		['s == Show.zero()', 's != Show.zero()'], ['s == Show.version'])!
}

fn test_compound_assignments_of_mixed_integers() ! {
	expect('fn check(a u32, idx u32, b u8) {
	mut x := a
	if idx < 31 {
		x |= 1 << idx
		assert x & (u32(1) << idx) != 0
		x &= ~(1 << idx)
		assert x & (u32(1) << idx) == 0
	}
	mut sum := 5
	sum += b
	assert sum >= 5
	assert sum == 5
}',
		['x & (u32(1) << idx) != 0', 'x & (u32(1) << idx) == 0', 'sum >= 5'], ['sum == 5'])!
}

fn test_stored_integers_are_narrowed() ! {
	expect('fn check(n int) {
	mut a := [2]u8{}
	if n >= 0 && n < 10 {
		a[0] = n + `0`
		assert a[0] >= `0` && a[0] <= `9`
	}
	a[1] = n & 1023
	assert a[1] == n & 255
	assert a[1] == n & 1023
}',
		['a[0] >= `0`', 'a[1] == n & 255'], ['a[1] == n & 1023'])!
}

fn test_operands_before_a_call_that_changes_them() ! {
	expect('struct P { mut: x int }
fn zero(mut p P) int { p.x = 0 return 1 }
fn check(mut p P) int {
	if p.x != 0 {
		return 10 / p.x + zero(mut p)
	}
	return p.x / 2 + zero(mut p)
}',
		['p.x / 2'], ['divisor is nonzero: 10 / p.x', 'overflow: 10 / p.x', 'overflow: p.x / 2'])!
}

fn test_functions_that_may_end_without_a_result() ! {
	expect('fn check(n int) int {
	for i in 0 .. 3 {
		if i == n || i == 2 { return i }
	}
}',
		['returns on every path'], []string{})!
	expect('fn check(n int) int {
	for i in 0 .. 3 {
		if i == n { return i }
	}
}',
		[]string{}, ['returns on every path'])!
}

fn test_select_runs_any_ready_arm() ! {
	expect('fn check(a chan int, b chan int, n int) {
	mut r := 0
	select {
		x := <-a {
			r = 1
			_ = x
		}
		b <- n {
			r = 2
		}
	}
	assert r == 1 || r == 2
	assert r == 1
}',
		['r == 1 || r == 2'], ['r == 1'])!
	expect('fn check(a chan int) {
	mut r := 7
	select {
		_ := <-a {
			return
		}
		else {
			r = 8
		}
	}
	assert r == 8
	assert r == 7
}',
		['r == 8'], ['r == 7'])!
}

fn test_references_that_are_assigned_again() ! {
	expect('struct P { mut: x int }
fn check() {
	mut p := P{x: 1}
	mut q := P{x: 2}
	mut r := &p
	r.x = 5
	r = &q
	r.x = 6
	assert q.x == 2
}',
		[]string{}, ['q.x == 2'])!
	expect('struct P { mut: x int }
fn check(a &P) {
	before := a.x
	unsafe {
		a.x = 3
	}
	assert a.x == before
}',
		[]string{}, ['a.x == before'])!
	expect('fn check(p &u8, n int) {
	mut c := 0
	mut q := unsafe { p }
	unsafe {
		if *q == 0 {
			q++
			c++
		}
	}
	assert c <= 1
	assert p == q
}',
		['c <= 1'], ['p == q'])!
}

fn test_writes_through_a_pointer() ! {
	expect('struct Cell { mut: value int }
fn check(p &Cell) {
	before := p.value
	mut alias := p
	alias.value = 1
	assert p.value == before
}',
		[]string{}, ['p.value == before'])!
	expect('fn check(p &u8, i int, b &int) {
	before := *b
	mut a := [1, 2]
	unsafe {
		*(p + i) = 3
	}
	assert a[0] == 1
	assert *b == before
}',
		['a[0] == 1'], ['*b == before'])!
	expect('struct Grid { mut: rows [][]int n int }
fn check(mut g Grid, i int) {
	g.rows[i][0] = 4
	g.n = 3
	assert g.n == 3
}',
		['g.n == 3'], ['g.rows[i]', 'g.rows[i][0]'])!
}

fn test_matches_of_fields_and_mutable_values() ! {
	expect('struct A { mut: n int }
type Num = A | int | string
struct Holder { v Num }
fn check(h Holder, mut n Num) {
	r := match h.v {
		int { 1 }
		string { 2 }
		else { 3 }
	}
	assert r >= 1 && r <= 3
	match mut n {
		A { n.n = 4 }
		else {}
	}
	assert r == 1
}',
		['r >= 1 && r <= 3'], ['r == 1'])!
}

fn test_matches_with_conditions() ! {
	expect('fn check(a f64) {
	mut p := 0
	r := match true {
		a < 1.0 {
			p = 1
			p
		}
		a < 2.0 && p == 0 { 2 }
		else { 3 }
	}
	assert (r == 1) == (p == 1)
	assert r != 2 || a >= 1.0
	assert r != 3
}',
		['(r == 1) == (p == 1)', 'r != 2 || a >= 1.0'], ['r != 3'])!
}

fn test_jumps_as_the_value_of_a_branch() ! {
	expect('fn check() {
	mut s := 0
	for i in 0 .. 4 {
		mut k := 0
		k = if i != 1 { 5 } else { continue }
		s += k
		assert i != 1
	}
	assert s == 15
	assert s == 20
}',
		['i != 1', 's == 15'], ['s == 20'])!
	expect('fn check() {
	mut s := 0
	for i in 0 .. 4 {
		mut k := 0
		k = if i != 2 { 5 } else { break }
		s += k
	}
	assert s == 10
	assert s == 15
}',
		['s == 10'], ['s == 15'])!
}

fn test_division_of_literals() ! {
	expect('fn check() {
	assert 7 / 2 == 3
	assert -7 / 2 == -3
	assert -7 % 2 == -1
	assert 7 / 2 == 4
}',
		['7 / 2 == 3', '-7 / 2 == -3', '-7 % 2 == -1'], ['7 / 2 == 4'])!
}

fn test_arrays_with_numbered_elements() ! {
	expect('fn check(n int) {
	if n > 0 && n < 100 {
		a := []int{len: n, init: index * 2}
		assert a.len == n
		b := []int{len: n, init: 10 / index}
		assert a[0] == 1 && b.len == n
	}
}',
		['index * 2', 'a.len == n'], ['nonzero: 10 / index', 'a[0] == 1'])!
}

fn test_sorting_with_a_closure() ! {
	expect('fn check(n int) {
	mut a := [3, 1, 2]
	a.sort_with_compare(fn (x &int, y &int) int { return if *x < *y { -1 } else { 1 } })
	assert a.len == 3
	assert a[0] == 3
}',
		['a.len == 3'], ['a[0] == 3'])!
}

fn test_values_that_are_only_partly_known() ! {
	expect('struct P { 
mut:
	name string
	th   thread
	x    int
}
fn work(n int) {}
fn check(mut p P, a string) {
	p.name = "ab"
	p.name += "c"
	assert p.name.len == 3
	p.th = spawn work(3)
	p.x = 3
	assert p.x == 3
	s := @OS
	assert s == "linux"
}',
		['p.name.len == 3', 'p.x == 3'], ['s == "linux"'])!
	expect('fn check(a string, b string) {
	if a.len < 10 && b.len < 10 {
		r := (a + b) in ["ab", "cd"]
		assert r == (a + b == "ab" || a + b == "cd")
		assert r
	}
}',
		['r == (a + b == "ab"'], ['assert r'])!
}

fn test_long_strings_keep_their_length() ! {
	expect('fn check() {
	mut s := "x"
	for _ in 0 .. 10 { s += s }
	assert s.len == 1024
	assert s[5] == `x`
}',
		['s.len == 1024'], ['s[5] == `x`'])!
}

fn test_a_call_can_point_a_reference_at_another_object() ! {
	declarations := 'struct P { mut: n int }
fn retarget(mut r &P, q &P) { r = unsafe { q } }
'
	for call in ['retarget(mut r, &y)', 'hidden(mut r, &y)', 'f := retarget\n	f(mut r, &y)'] {
		expect('${declarations}fn check() {
	mut x := P{ n: 1 }
	mut y := P{ n: 0 }
	mut r := &x
	${call}
	x.n = 5
	assert x.n == 5
	assert r.n == 5
}',
			['x.n == 5'], ['r.n == 5'])!
	}
}

fn test_an_array_stored_in_an_array_is_shared() ! {
	expect('fn check() {
	mut x := [1, 2]
	mut a := [2][]int{}
	a[0] = x
	mut b := a[0]
	if b.len > 1 { b[1] = 6 }
	assert x.len == 2
	assert x[1] == 2
}',
		['x.len == 2'], ['b[1]', 'x[1] == 2'])!
	program := generate_partial('maps.v', 'fn check() {
	x := { "a": 1 }
	mut a := [2]map[string]int{}
	unsafe { a[0] = x }
	a[0]["a"] = 5
	assert x["a"] == 1
}',
		64)!
	assert program.skipped.len == 1
}

fn test_operands_that_a_call_changes_can_be_evaluated_twice() ! {
	declarations := 'struct P { mut: x int }
fn zero(mut p P) int { p.x = 0 return 1 }
'
	expect('${declarations}fn check() {
	mut p := P{ x: 1 }
	mut a := [1, 2, 3]
	a[p.x] = zero(mut p)
	assert a.len == 3
	assert a[0] == 1
	assert a[1] == 1
}',
		['a[p.x]', 'a.len == 3', 'a[0] == 1'], ['a[1] == 1'])!
	expect('${declarations}fn half(n int) int { return 100 / n }
fn check(n int, d int) {
	mut p := P{ x: 5 }
	r := half(n) + zero(mut p)
	assert p.x == 5
}',
		[], ['addition does not overflow', 'p.x == 5'])!
}

fn test_branches_with_several_values() ! {
	expect('fn check(c int) {
	mut k := 1
	a, b := if c > 0 {
		1, 2
	} else {
		k = 2
		3, 10 / c
	}
	assert k == 1 || k == 2
	assert a == 1
}',
		['k == 1 || k == 2'], ['division divisor', 'a == 1'])!
}

fn test_loops_that_assign_to_a_mut_element() ! {
	expect('fn check(mut a []int) {
	k := 3
	for mut x in a { x = 5 }
	assert k == 3
	assert a[0] == 1
}',
		['k == 3'], ['a[0]', 'a[0] == 1'])!
}

fn test_literals_without_a_known_storage() ! {
	expect('fn check(x u64, y int) {
	n := 1
	if x > 4294967295 { assert n == 1 }
	assert x == 4294967295
	assert (y & 0xffffffff) == y
}',
		['n == 1'], ['x == 4294967295', '(y & 0xffffffff) == y'])!
	expect('fn check() {
	n := 1
	x := 1 << 40
	assert n == 1
	assert x == 0
}',
		['n == 1'], ['shifted literal fits', 'x == 0'])!
	expect('fn check(r rune) {
	if r == -1 { assert r == 5 }
}', [], ['r == 5'])!
}

fn test_loops_that_change_the_type_of_an_unmodeled_local() ! {
	expect('struct N { mut: next &N = unsafe { nil } k int }
fn make(n int) &N { return &N{ k: n } }
fn check(p &N, n int) {
	mut node := unsafe { p }
	mut b := [1]
	for i in 0 .. n {
		for j in 0 .. n {
			for l in 0 .. n {
				for u in 0 .. n {
					if i == l { node = node.next }
					if u == j { node = make(3) }
				}
			}
		}
	}
	assert b[0] == 1
	assert node.k == 3
}',
		['b[0] == 1'], ['node.k == 3'])!
}

fn test_matches_with_every_case() ! {
	expect('struct P { x int }
type Num = int | string | P
fn check(n Num, b bool, small u8) {
	mut k := 0
	match n {
		int { k = 1 }
		string { k = 2 }
		P { k = 3 }
	}
	assert k > 0
	assert k < 3
	mut j := 0
	match b {
		true { j = 1 }
		false { j = 2 }
	}
	assert j > 0
	assert j == 1
}',
		['k > 0', 'j > 0'], ['k < 3', 'j == 1'])!
	expect('const word = "abc"
fn check(s string) {
	k := match s {
		word { 1 }
		"x" { 2 }
		else { 3 }
	}
	assert k > 0
	assert k == 2
}',
		['k > 0'], ['k == 2'])!
	expect('fn check(t int) {
	mut b := [1, 2]
	mut r := match t {
		1 { unsafe { b } }
		else { [3] }
	}
	assert b[0] == 1
	r[0] = 9
	assert b.len == 2
	assert b[0] == 1 && b.len == 2
}',
		['b[0] == 1', 'b.len == 2'], ['r[0]', 'b[0] == 1 && b.len == 2'])!
}

fn test_array_elements_with_computed_defaults() ! {
	expect('struct D { f int = side() }
fn side() int { return 3 }
fn check(n int) {
	if n < 0 || n > 100 { return }
	r := []D{len: n + 1}
	assert r.len == n + 1
	assert r[0].f == 4
}',
		['r.len == n + 1'], ['r[0].f == 4'])!
}

fn test_threads_can_call_methods() ! {
	expect('struct Server { mut: n int }
fn (mut s Server) run(k int) { s.n = k }
fn check(n int) {
	mut s := Server{ n: 1 }
	mut p := &s
	k := 2
	spawn p.run(10 / n)
	assert k == 2
	assert s.n == 1
}',
		['k == 2'], ['division divisor', 's.n == 1'])!
	program := generate_partial('spawn.v', 'struct Server { n int }
@[verify]
@[requires: k > 0]
fn (s Server) run(k int) { assert k > 0 }
fn check(s &Server) { spawn s.run(0) }',
		64)!
	assert program.skipped.len > 0
}

fn test_methods_named_at_compile_time_can_change_the_receiver() ! {
	expect('struct M { mut: a int }
fn (mut m M) from(x int) { m.a = x }
fn check[T](v T, n int) {
	mut m := M{ a: 1 }
	k := 3
	\$for method in T.methods {
		m.\$method(n)
		assert k == 3
		assert m.a == 1
	}
}
fn main() { check(M{}, 1) }',
		['k == 3'], ['m.a == 1'])!
}

fn test_references_to_unmodeled_elements() ! {
	expect('struct P { x int }
struct H { kids []P }
fn read(p &P) int { return p.x }
fn check(h H) {
	k := 3
	child := h.kids[0]
	t := read(&child)
	assert k == 3
	assert t == 0
}',
		['k == 3'], ['h.kids[0]', 't == 0'])!
}

fn test_updates_on_the_heap() ! {
	expect('struct P { a int b int }
fn check(o P) {
	k := 3
	r := &P{ ...o, a: 10 / o.b }
	assert k == 3
	assert r.b == 4
}',
		['k == 3'], ['division divisor', 'r.b == 4'])!
}

fn test_every_member_of_an_unmodeled_enum_can_be_missing() ! {
	expect('enum Odd { aa = int(sizeof(int)) bb }
fn odd(k int) Odd { return unsafe { Odd(k) } }
fn check() {
	n := 1
	mut k := 0
	match odd(77) {
		Odd.aa { k = 1 }
		Odd.bb { k = 2 }
	}
	assert n == 1
	assert k > 0
}',
		['n == 1'], ['k > 0'])!
	// A member can have the name of a type.
	expect('enum Kind { bool = int(sizeof(int)) other }
struct Token { kind Kind }
fn check(t Token) {
	n := 1
	mut k := 0
	match t.kind {
		Kind.other { k = 1 }
		Kind.bool { k = 2 }
	}
	assert n == 1
	assert k > 0
}',
		['n == 1'], ['k > 0'])!
}

fn test_unmodeled_values_can_be_other_names_of_arrays() ! {
	expect('fn yes() bool { return true }
fn check() {
	mut s := [1, 2]
	mut a := [0]
	mut b := 0
	b, a = if yes() { 1, s } else { 2, [4] }
	if a.len > 0 { a[0] = 0 }
	assert s.len == 2
	assert s[0] == 1
	_ = b
}',
		['s.len == 2'], ['s[0] == 1'])!
}

fn test_strings_assigned_in_value_branches() ! {
	expect('fn check(c bool) {
	mut s := "ab"
	n := if c {
		s = "xyz"
		1
	} else {
		2
	}
	assert n == 2 || s.len == 3
	assert n == 1 || s == "ab"
	assert s == "ab"
}',
		['n == 2 || s.len == 3', 'n == 1 || s == "ab"'], ['s == "ab"'])!
}

fn test_labelled_jumps_leave_the_named_loop() ! {
	expect('fn check() {
	mut n := 0
	mut k := 0
	outer: for i in 0 .. 3 {
		for j in 0 .. 3 {
			if j == 1 { continue outer }
			if i == 2 { break outer }
			n++
		}
		k = 9
	}
	assert n == 2
	assert k == 0
	assert n == 3
}',
		['n == 2', 'k == 0'], ['n == 3'])!
	expect('fn check(n int) {
	mut s := 0
	outer: for {
		for {
			s = 4
			if n > 3 { break outer }
			s = 5
		}
	}
	assert s == 4
	assert s == 5
}',
		['s == 4'], ['s == 5'])!
}

fn test_jumps_run_the_defers_of_the_blocks_they_leave() ! {
	expect('fn check(n int) {
	mut z := 0
	outer: for i in 0 .. 2 {
		defer { z += 10 }
		for _ in 0 .. 2 {
			defer { z++ }
			if i == n { continue outer }
		}
	}
	assert n != 0 || z == 23
	assert n != 5 || z == 24
	assert z == 24
}',
		['n != 0 || z == 23', 'n != 5 || z == 24'], ['z == 24'])!
}

fn test_jumps_leave_the_arms_of_a_smart_cast() ! {
	expect('type Sum = int | string | bool
fn check(xs []Sum) {
	n := 1
	mut r := 0
	for x in xs {
		match x {
			int {
				if x == 3 { break }
				r = x
			}
			string {
				if x.len == 0 { continue }
				r = 3
			}
			else { r = 1 }
		}
	}
	assert n == 1
	assert r != 3
}',
		['n == 1'], ['r != 3'])!
}

fn test_value_branches_change_arrays_and_run_defers() ! {
	expect('fn check(k int) {
	mut z := 0
	mut a := [1, 2]
	v := match k {
		1 {
			defer { z += 10 }
			a << 5
			z + 1
		}
		2 {
			a[0] = 7
			5
		}
		else { 6 }
	}
	assert k != 1 || (z == 10 && v == 1 && a.len == 3)
	assert k != 2 || (z == 0 && v == 5 && a[0] == 7)
	assert a[0] == 1
	assert z == 0
}',
		['k != 1', 'k != 2'], ['a[0] == 1', 'z == 0'])!
}

fn test_struct_updates_with_value_branches() ! {
	expect('struct Point { x int y int }
fn check(c bool) {
	p := Point{ x: 1, y: 2 }
	q := Point{ ...p, y: if c { 3 } else { 4 } }
	assert q.x == 1
	assert q.y == 3 || q.y == 4
	assert q.y == 3
}',
		['q.x == 1', 'q.y == 3 || q.y == 4'], ['assert q.y == 3'])!
}

fn test_static_and_shared_variables_are_unknown() ! {
	expect('@[unsafe]
fn check() {
	k := 1
	mut static n := 0
	n++
	assert k == 1
	assert n == 1
}',
		['k == 1'], ['n++', 'n == 1'])!
	expect('struct Point { mut: x int }
fn check() {
	k := 1
	shared m := Point{ x: 1 }
	lock m { m.x = 3 }
	assert k == 1
	rlock m { assert m.x == 3 }
}',
		['k == 1'], ['m.x == 3'])!
}

fn test_closed_channels_are_unknown() ! {
	expect('fn check() {
	k := 1
	ch := chan int{cap: 2}
	ch <- 5
	ch.close()
	x := <-ch
	assert k == 1
	assert x == 5
}',
		['k == 1'], ['x == 5'])!
}

fn test_handlers_of_several_results() ! {
	expect('fn pair(n int) !(int, int) {
	if n > 0 { return 1, 2 }
	return error("x")
}
fn check(n int) {
	mut k := 1
	a, _ := pair(n) or {
		k = 2
		3, 4
	}
	assert k == 1 || k == 2
	assert k == 1
	assert a == 7
}',
		['k == 1 || k == 2'], ['assert k == 1', 'a == 7'])!
}

fn test_compound_bit_operations_on_unmodeled_numbers() ! {
	expect('union Bits { mut: f f64 u u64 }
fn check(f f64) {
	k := 1
	mut b := Bits{}
	b.f = f
	mut m := unsafe { b.u }
	m |= u64(1) << 52
	assert k == 1
	assert m == 3
}',
		['k == 1'], ['m == 3'])!
}

// Jumps join states that parted earlier, and both can have written to a map.
fn test_map_writes_survive_jumps() ! {
	expect('fn check(n int) {
	mut m := map[int]int{}
	for i in 0 .. 2 {
		if i == n { continue }
		m[i] = 7
	}
	assert n == 0 || m[0] == 7
	assert n != 1 || m.len == 1
	assert n != 1 || m[0] == 0
}',
		['n == 0 || m[0] == 7', 'n != 1 || m.len == 1'], ['n != 1 || m[0] == 0'])!
	expect('fn check(n int) {
	mut m := map[int]int{}
	outer: for i in 0 .. 2 {
		m[i] = 1
		for _ in 0 .. 2 {
			if i == n { break outer }
			m[i] = 2
		}
	}
	assert n != 0 || (m.len == 1 && m[0] == 1)
	assert n != 1 || (m[0] == 2 && m[1] == 1)
	assert m[1] == 0
}',
		['n != 0', 'n != 1'], ['m[1] == 0'])!
}

fn test_operands_change_the_map_or_channel_that_they_belong_to() ! {
	expect('fn check(c bool) {
	mut m := map[int]int{}
	m[1] = 1
	m[2] = if c {
		m[3] = 6
		5
	} else {
		0
	}
	assert !c || m.len == 3
	assert !c || m[3] == 6
	assert m.len == 2
}',
		['!c || m.len == 3', '!c || m[3] == 6'], ['assertion: assert m.len == 2'])!
	expect('fn may(n int) !int { if n > 2 { return error("x") } return n }
fn check() {
	k := 1
	mut m := map[int]int{}
	m[1] = 1
	x := m[may(5) or { m[3] = 9 3 }]
	assert k == 1
	assert x == 0
}',
		['k == 1'], ['x == 0'])!
	expect('fn may(n int) !int { if n > 2 { return error("x") } return n }
fn check() {
	k := 1
	mut m := map[int]int{}
	m[1] = 1
	y := may(5) or { m[8] = 1 8 } in m
	assert k == 1
	assert !y
}',
		['k == 1'], ['!y'])!
	expect('fn may(n int) !int { if n > 2 { return error("x") } return n }
fn check() {
	ch := chan int{cap: 5}
	ch <- may(5) or { ch <- 1 2 }
	assert ch.len >= 1
	assert ch.len == 1
}',
		['ch.len >= 1'], ['assertion: assert ch.len == 1'])!
}

fn test_dump_can_run_a_str_method() ! {
	expect('struct P { mut: x int }
struct Hold { mut: p &P = unsafe { nil } }
const hold = &Hold{}
type MyInt = int
fn (m MyInt) str() string { unsafe { mut h := hold h.p.x = 50 } return "m" }
fn setp(p &P) { unsafe { mut h := hold h.p = p } }
fn check() {
	mut p := &P{ x: 1 }
	setp(p)
	p.x = 2
	k := MyInt(3)
	dump(k)
	assert k == 3
	assert p.x == 2
}',
		['k == 3'], ['p.x == 2'])!
}

fn test_loops_run_inside_a_defer() ! {
	expect('fn check(n int) {
	k := 1
	mut x := 0
	defer {
		for i in 0 .. n { x = i }
		assert k == 1
		assert x == 0
	}
	x = 0
}',
		['k == 1'], ['x == 0'])!
	expect('fn check(n int) {
	k := 1
	mut x := 0
	if n > 3 {
		defer(fn) {
			assert n ^ n == 0
			assert x == 0
		}
	}
	x = 5
}',
		['n ^ n == 0'], ['x == 0'])!
}

fn test_a_guard_binds_several_results() ! {
	expect('fn two(n int) !(int, int) { if n > 2 { return error("x") } return n, 1 }
fn check(n int) {
	mut k := 0
	if a, b := two(n) {
		k = 1
		assert k == 1
		assert a == b
	} else {
		k = 2
	}
	assert k > 0
	assert k == 1
}',
		['k > 0'], ['a == b', 'k == 1'])!
}

fn test_whole_structs_are_stored_through_a_mut_parameter() ! {
	expect('struct P { mut: x int y int }
fn check(mut m P) {
	*m = P{ x: 4 }
	assert m.x == 4 && m.y == 0
	assert m.y == 1
}',
		['m.x == 4 && m.y == 0'], ['m.y == 1'])!
	expect('struct P { mut: x int }
fn (a P) + (b P) P { return P{ x: a.x ^ b.x } }
fn check(b P) {
	k := 1
	mut a := P{ x: 4 }
	a += b
	assert k == 1
	assert a.x == 4
}',
		['k == 1'], ['a.x == 4'])!
}

fn test_literals_spread_other_values() ! {
	// An unconstrained array can already have the maximum length.
	expect('fn check(a []int) {
	b := [...a, 3]
	k := 1
	assert k == 1
	assert b.len == 1
}',
		['k == 1'], ['sequence length is in range: [...a, 3]', 'b.len == 1'])!
	expect('struct Opts { a int b int }
type Alias = Opts
fn check(o Opts) {
	p := Alias{ ...o, a: 2 }
	assert p.a == 2 && p.b == o.b
	assert p.b == 0
}',
		['p.a == 2 && p.b == o.b'], ['p.b == 0'])!
}

fn test_numbers_of_different_widths_join() ! {
	expect('fn check(c bool, a u8, b u16) {
	x := if c { u32(a) } else { u32(b) }
	k := 1
	assert k == 1
	assert x == 0
}',
		['k == 1'], ['x == 0'])!
}

fn test_a_local_passed_twice_can_change_through_either_name() ! {
	expect('struct P { mut: x int }
fn mix(mut a P, b &P) int {
	old := b.x
	a.x = 9
	return b.x ^ old
}
fn check() {
	k := 1
	mut p := P{ x: 1 }
	r := mix(mut p, p)
	assert k == 1
	assert r == 0
}',
		['k == 1'], ['r == 0'])!
}

fn test_computed_functions_can_change_what_they_receive() ! {
	expect('type Setter = fn (mut p P)
struct P { mut: x int }
fn check(f voidptr) {
	k := 1
	mut p := P{ x: 1 }
	Setter(f)(mut p)
	assert k == 1
	assert p.x == 1
}',
		['k == 1'], ['p.x == 1'])!
	expect('fn check(n int) {
	k := 1
	mut m := [1, 2]
	fn (mut a []int) { a[0] = 7 }(mut m)
	assert k == 1
	assert m[0] == 1
}',
		['k == 1'], ['in bounds: a[0]', 'in bounds: m[0]', 'm[0] == 1'])!
	expect('fn check(n int) {
	k := 1
	mut m := [1, 2]
	spawn fn (mut a []int) { a[0] = 7 }(mut m)
	assert k == 1
	assert m[0] == 1
}',
		['k == 1'], ['in bounds: a[0]', 'in bounds: m[0]', 'm[0] == 1'])!
}

fn test_function_literals_keep_channels_and_maps() ! {
	expect('fn check() {
	k := 1
	ch := chan int{cap: 2}
	spawn fn [ch] () { ch <- 1 }()
	assert k == 1
	assert ch.len == 0
}',
		['k == 1'], ['ch.len == 0'])!
	expect('fn fill(mut m map[int]int) { m[3] = 4 }
fn check() {
	k := 1
	mut m := map[int]int{}
	fill(mut m)
	assert k == 1
	assert m.len == 0
}',
		['k == 1'], ['m.len == 0'])!
}

fn test_unions_and_raw_places_are_written() ! {
	expect('union Cells { mut: e [4]int f [2][2]int }
fn check(mut m Cells, i int) {
	k := 1
	m.e[1] = 3
	assert k == 1
	unsafe { assert m.f[0][1] == 0 }
}',
		['k == 1'],
		['in bounds: m.e[1]', 'in bounds: m.f[0]', 'in bounds: m.f[0][1]', 'm.f[0][1] == 0'])!
	expect('struct Song { mut: path string n int }
fn check(mut s Song) {
	s.n = 2
	k := 1
	old := s.path.len
	unsafe { s.path.str = nil }
	assert k == 1
	assert s.path.len == old
}',
		['k == 1'], ['s.path.len == old'])!
}

fn test_several_places_are_assigned_beside_an_overload() ! {
	expect('struct V { x int }
fn (a V) + (b V) V { return V{ a.x ^ b.x } }
struct S { mut: p [8]int }
fn check(mut s S, i int, l int) {
	if i < 0 || i > 6 { return }
	k := 1
	s.p[i], s.p[i + 1] = l, 2
	assert k == 1
	assert s.p[0] == 5
}',
		['k == 1'], ['s.p[0] == 5'])!
}

fn test_branches_of_plain_values_can_read_arrays() ! {
	expect('struct S { mut: flags []bool }
fn check(a []int, b []int) {
	mut s := S{}
	k := 1
	s.flags = if a.len > b.len { []bool{len: a.len} } else { []bool{len: b.len} }
	assert k == 1
	assert s.flags.len == a.len
}',
		['k == 1'],
		['[]bool{len: a.len}', '[]bool{len: b.len}', 's.flags.len == a.len'])!
	expect('fn check(c bool) {
	mut a := [1, 2]
	mut b := if c { a } else { [3, 4] }
	b[0] = 9
	assert a[0] == 1
}',
		[], ['a[0] == 1'])!
}

fn test_patterns_of_an_integer_match_are_expressions() ! {
	expect('const ids = {"a": 1, "b": 2}
fn check(t int) {
	mut k := 0
	match t {
		ids["a"], ids["z"] { k = 1 }
		ids["b"] { k = 2 }
		else { k = 3 }
	}
	assert k > 0
	assert t != 7 || k == 3
}',
		['k > 0'], ['t != 7 || k == 3'])!
	expect('fn check(t u32) {
	mut k := 0
	match t {
		0xfeedfacf { k = 1 }
		else { k = 2 }
	}
	assert k > 0
	assert k == 2
}',
		['k > 0'], ['k == 2'])!
}

fn test_members_named_like_keywords() ! {
	expect('enum Res { @continue stop }
fn check(r Res, s string) {
	x := Res.from(s) or { Res.stop }
	assert r == .continue || r == .stop
	assert Res.continue != .stop
	assert x == .stop
}',
		['Res.continue != .stop'], ['r == .continue || r == .stop', 'x == .stop'])!
}

fn test_membership_evaluates_calls() ! {
	expect('struct P { mut: x int }
fn (mut p P) bump() int { p.x++ return p.x }
fn check(n int) {
	k := 1
	mut p := P{}
	r := n in [p.bump(), p.bump()]
	assert k == 1
	assert p.x == 0
	assert r
}',
		['k == 1'], ['p.x == 0', 'assert r'])!
}

fn test_powers_and_unknown_methods_with_results() ! {
	expect('fn check(x f64) {
	k := 1
	y := x ** 2.0
	assert k == 1
	assert y >= 0.0
}',
		['k == 1'], ['y >= 0.0'])!
	expect('interface Color { rgba() (int, int) }
struct Red { r int }
fn (r Red) rgba() (int, int) { return r.r, 1 }
fn check(c Color) {
	k := 1
	if c is Red { return }
	a, b := c.rgba()
	assert k == 1
	assert a == b
}',
		['k == 1'], ['a == b'])!
}

fn test_loop_conditions_can_fail_and_change_locals() ! {
	expect('struct R { mut: n int }
fn (mut r R) next() !bool { r.n-- return r.n > 0 }
fn check(mut r R) ! {
	mut k := 0
	j := 1
	r.n = 3
	for r.next()! { k = 1 }
	assert j == 1
	assert r.n == 3
	assert k == 1
}',
		['j == 1'], ['r.n == 3', 'assertion: assert k == 1'])!
}

fn test_constants_and_globals_of_other_files() ! {
	expect('struct T { n int }
const table = T{ n: 5 }
fn over(t &T, r int) bool { return t.n > r }
fn check() {
	assert table.n == 5
	assert over(table, 4)
	assert over(table, 5)
}',
		['table.n == 5', 'over(table, 4)'], ['over(table, 5)'])!
}

fn test_fixed_results_take_the_literal() ! {
	expect('fn three() [3]f64 { return [1.0, 2.0, 3.0] }
fn grid() [2][2]f64 { return [[1.0, 2.0], [3.0, 4.0]] }
fn check() {
	k := 1
	a := three()
	mut b := unsafe { [1, 2] }
	b = []
	assert k == 1
	assert b.len == 0
	assert a.len == 3
	assert a[0] == 2.0
}',
		['k == 1', 'b.len == 0', 'a.len == 3'], ['a[0] == 2.0'])!
}

fn test_unsafe_code_assigns_to_variables_without_mut() ! {
	expect('fn check() {
	x := 3
	unsafe { x = 5 }
	assert x == 5
	assert x == 3
}',
		['x == 5'], ['x == 3'])!
	program := generate_partial('steps.v', 'fn check() {
	mut n := 0
	for i in 0 .. 3 {
		unsafe { i = i + 1 }
		n++
	}
	assert n == 3
}',
		64)!
	assert program.skipped.any(it.function_name == 'check')
}

fn test_a_nested_function_defer_runs_before_earlier_defers() ! {
	program := generate_partial('late.v', 'fn check(c bool) {
	mut x := 0
	defer { assert x == 0 }
	if c { defer(fn) { x = 5 } }
	x = 0
}',
		64)!
	assert program.skipped.any(it.function_name == 'check')
}

fn test_unknown_functions_receive_addresses() ! {
	expect('struct Pt { mut: x int }
fn seta(p &Pt) { unsafe { p.x = 5 } }
fn geta() fn (p &Pt) { return seta }
fn check() {
	k := 1
	mut p := Pt{ x: 1 }
	geta()(p)
	assert k == 1
	assert p.x == 1
}',
		['k == 1'], ['p.x == 1'])!
	expect('struct Pt { mut: x int }
fn seta(p &Pt) { unsafe { p.x = 5 } }
fn geta() fn (p &Pt) { return seta }
fn check() {
	k := 1
	mut p := Pt{ x: 1 }
	f := geta()
	f(p)
	assert k == 1
	assert p.x == 1
}',
		['k == 1'], ['p.x == 1'])!
	expect('struct Pt { mut: x int }
interface Shape { mut: poke(p &Pt) }
struct Sq { mut: n int }
fn (mut s Sq) poke(p &Pt) { unsafe { p.x = 9 } }
fn check(mut s Shape) {
	k := 1
	mut p := Pt{ x: 1 }
	if mut s is Sq { s.poke(p) }
	assert k == 1
	assert p.x == 1
}',
		['k == 1'], ['p.x == 1'])!
}

fn test_range_loops_read_bounds_and_variables_that_change() ! {
	for source in [
		'fn check() {
	n := 3
	mut k := 0
	for i in 0 .. n {
		k++
		unsafe { n = 1 }
	}
	assert k == 3
}',
		'fn check() {
	n := 3
	p := &n
	mut k := 0
	for i in 0 .. n {
		k++
		unsafe { *p = 1 }
	}
	assert k == 3
}',
		'fn check() {
	mut k := 0
	for i in 0 .. 3 {
		k++
		p := &i
		unsafe { *p = 2 }
	}
	assert k == 3
}',
	] {
		program := generate_partial('steps.v', source, 64)!
		if program.skipped.any(it.function_name == 'check') { continue }
		config := unknown_code_config() or { return }
		_, failing := verdicts(source, config)!
		assert failing.any(it.contains('k == 3') || it.contains('expansion is sufficient')
			|| it.contains('keeps its value')), source
	}
}

fn test_invariant_loops_forget_every_written_place() ! {
	for body in ['*m = Pt{ x: 7 }', 'm.x++', 'a[1]++', 'a[b[1] + 1]++', 'a.len = 2', 'm.in_.v = 1',
		'm.in_.v++', 'fx[1]++'] {
		source := 'struct In { mut: v int }
struct Pt { mut: x int in_ In }
fn check(mut m Pt, n int) {
	m = Pt{}
	mut a := [1, 2, 3, 4]
	b := [1, 2, 3, 4]
	mut fx := [1, 2, 3]!
	mut i := 0
	for i < n {
		assert i >= 0, "invariant"
		unsafe { ${body} }
		i++
	}
	assert m.x == 0 && m.in_.v == 0 && a.len == 4 && a[1] == 2 && a[3] == 4 && fx[1] == 2
}'
		program := generate_partial('written.v', source, 64)!
		if program.skipped.any(it.function_name == 'check') { continue }
		config := unknown_code_config() or { return }
		_, failing := verdicts(source, config)!
		assert failing.any(it.contains('m.x == 0')), body
	}
}

fn test_a_thread_keeps_copies_of_numbers() ! {
	expect('fn work(i int) { spawn fn (j int) { println(j) }(i) }
fn check() {
	mut n := 0
	for i in 0 .. 4 {
		work(i)
		n += i
	}
	assert n == 6
}',
		['n == 6'], [])!
}

fn test_an_option_result_of_an_unknown_function() ! {
	expect('fn split(s string) (?string, int) {
	mut n := 0
	for n < s.len { n++ if s[n - 1] == 64 { break } }
	if n == 0 { return none, 1 }
	return s, n
}
fn check(s string) int {
	name, size := split(s)
	first := name or { return 7 }
	assert first.len == size
	return 1
}',
		[], ['first.len == size'])!
}

fn test_an_empty_asm_block_keeps_values() ! {
	expect('fn check(n u64) {
	mut r := n
	k := 1
	$if arm64 {
		asm volatile arm64 {
			; +r (r)
		}
	}
	assert r == n
	assert k == 1
	assert r == 1
}',
		['r == n', 'k == 1'], ['r == 1'])!
}

fn test_an_enum_from_an_array_keeps_its_methods() ! {
	expect('enum Size { small large }
fn (s Size) bytes() int { return if s == .small { 1 } else { 2 } }
fn check() {
	k := 1
	for s in [Size.small, .large] {
		n := s.bytes()
		assert n < 0
	}
	assert k == 1
}',
		['k == 1'], ['n < 0', 'n < 0'])!
}

fn test_rows_of_fixed_arrays_have_their_length() ! {
	expect('fn check(m [3][2]f64) {
	x := m[2][1]
	assert x < 1.0 || x >= 1.0 || x != x
	assert m[0][1] == x
}', [
		'x != x',
	], ['m[0][1] == x'])!
}

fn test_a_local_function_value_hides_a_function() ! {
	expect('struct Pt { mut: x int }
fn give(p Pt) int { return p.x }
fn seta(p &Pt) { unsafe { p.x = 5 } }
fn geta() fn (p &Pt) { return seta }
fn check() {
	k := 1
	mut p := Pt{ x: 1 }
	give := geta()
	give(p)
	assert k == 1
	assert p.x == 1
}',
		['k == 1'], ['p.x == 1'])!
}

fn test_bodies_over_elements_run_for_every_element() ! {
	counter := 'struct P { mut: x int }
fn bump(mut p P) int { if p.x < 1000 { p.x++ }; return 1 }
'
	expect(counter + 'fn check() {
	mut p := P{x: 0}
	k := 2
	b := [1, 2, 3].map(bump(mut p))
	assert k == 2
	assert p.x <= 1
}',
		['assert k == 2'], ['assert p.x <= 1'])!
	expect(counter + 'fn check() {
	mut p := P{x: 0}
	b := [1, 2, 3].any(bump(mut p) == 2)
	assert p.x <= 1
}',
		[], ['assert p.x <= 1'])!
	expect(counter + 'fn check() {
	mut p := P{x: 0}
	b := []int{len: 3, init: bump(mut p) }
	assert b.len == 3
	assert p.x <= 1
}',
		['assert b.len == 3'], ['assert p.x <= 1'])!
}

fn test_values_of_locked_blocks_are_unknown() ! {
	expect('struct L { mut: x int }
struct T { l shared L }
fn check(t &T) {
	n := lock t.l { t.l.x = 4; t.l.x }
	m := rlock t.l { t.l.x }
	assert n == m
}',
		[], ['assert n == m'])!
}

fn test_failures_are_forwarded_or_panic() ! {
	may := 'fn may(x int) !int { if x > 1 { return error("x") }; return x }
'
	expect(may + 'fn check(x int) !int {
	y := int(may(x)!)
	assert y <= 1
	assert y == 0
	return y
}',
		['assert y <= 1'], ['assert y == 0'])!
	// `err` can be another variable in a block of a handler.
	expect(may + 'fn check(x int) {
	z := may(x) or {
		if x > 5 {
			err := may(2) or { 7 }
			assert err == 7
		}
		return
	}
	assert z <= 1
}',
		['assert z <= 1'], ['assert err == 7'])!
}

fn test_a_map_with_many_changes_is_unknown() ! {
	expect('fn check(n int) {
	mut m := map[int]int{}
	for i in 0 .. n { m[i] = i }
	assert n == n
	assert m.len == n
}',
		['assert n == n'], ['expansion is sufficient', 'assert m.len == n'])!
}

fn test_a_goto_to_a_later_label() ! {
	expect('fn check(n int) int {
	mut r := 1
	if n > 3 {
		r = 2
		unsafe { goto done }
	}
	r = 3
	done:
	assert r != 1
	assert r == 3
	return r
}',
		['assert r != 1'], ['assert r == 3'])!
	for source in [
		'fn check(n int) { mut r := 0; again: r++; if r < n { unsafe { goto again } } }',
		'fn check(n int) { if n > 0 { defer { assert n > 0 }; unsafe { goto done } }; done: assert true }',
	] {
		program := generate_partial('goto.v', source, 64)!
		assert program.skipped.len == 1, source
		assert program.skipped[0].reason.contains('goto'), program.skipped.str()
		assert program.obligations.len == 0
	}
}

fn test_raw_assembly_can_write_what_it_reaches() ! {
	expect('fn check(p &u64) {
	mut out := u64(0)
	mut a := u64(5)
	q := voidptr(&a)
	k := 3
	asm volatile arm64 raw {
		"ldr %x[out], [%[p]]; str xzr, [%[q]]"
		; =&r (out)
		; r (p)
		  r (q)
		; memory
	}
	assert k == 3
	assert out == 0
	assert a == 5
}',
		['assert k == 3'], ['assert out == 0', 'assert a == 5'])!
}

fn test_the_address_of_a_variant() ! {
	expect('type Any = int | string
fn check(mut x Any) {
	k := 1
	if x is int {
		p := &(x as int)
		unsafe { *p = 5 }
		assert k == 1
		assert x == 3
	}
}',
		['assert k == 1'], ['`x as int` holds', 'assert x == 3'])!
}

fn test_numbers_in_fixed_fields_are_stepped() ! {
	expect('struct P { mut: calls [4]int }
fn check(mut p P, i int) {
	p.calls[i]++
	assert p.calls[0] == 0
}',
		[], ['index', 'overflow', 'assert p.calls[0] == 0'])!
}

fn test_fixed_arrays_of_branches_and_literals() ! {
	expect('fn check(c bool, a [4]u8, b [4]u8) {
	x := if c { a } else { b }
	assert x.len == 4
	assert !c || x[1] == a[1]
	assert x[1] == a[1]
}',
		['assert x.len == 4', 'assert !c || x[1] == a[1]'], ['assert x[1] == a[1]'])!
	expect('struct A { a [4]u8 }
fn made(a [4]u8) A { return A{a} }
fn check(n u8) {
	x := made([n, 2, 3, 4])
	assert x.a.len == 4
	assert x.a[1] == 3
}',
		['assert x.a.len == 4'], ['assert x.a[1] == 3'])!
}

fn test_writes_through_a_cast_pointer() ! {
	expect('fn check() {
	mut a := [1, 2]
	k := 2
	unsafe { (&int(a.data))[1] = 5 }
	assert k == 2
	assert a[1] == 2
}',
		['assert k == 2'], ['assert a[1] == 2'])!
}

fn test_a_loop_variable_changed_through_a_pointer() ! {
	config := unknown_code_config() or { return }
	source := 'fn set(p &int) { unsafe { *p = 9 } }
fn check() { for i in 0 .. 3 { set(&i) } }'
	_, failing := verdicts(source, config)!
	assert failing.len > 0
	assert failing.all(it.contains('keeps its value')), failing.str()
}

fn test_defers_of_a_function_literal() ! {
	expect('fn check(k int) {
	f := fn (n int) int {
		defer { assert n > 0 }
		if n == 0 { return 1 }
		assert n != 0
		return 2
	}
}',
		['assert n != 0'], ['assert n > 0', 'assert n > 0'])!
}

fn test_queries_are_unknown() ! {
	expect('struct U { id int
 name string }
fn check(db voidptr, n int) ! {
	k := 3
	users := sql db { select from U where id == n }!
	assert k == 3
	assert users.len == 1
}',
		['assert k == 3'], ['assert users.len == 1'])!
}

fn test_wide_literal_arithmetic_is_unknown() ! {
	expect('fn check(k int) i64 {
	x := i64(-9223372036854775807 - 1)
	assert k == k
	assert x < 0
	return x
}',
		['assert k == k'], ['the literal result fits its type', 'assert x < 0'])!
}

fn test_rows_of_nested_arrays_are_stepped() ! {
	expect('fn check(i int) {
	mut rows := [][]int{len: 4, init: []int{len: 4}}
	k := i
	rows[1][2]++
	assert k == i
	assert rows[1][2] == 0
}',
		['assert k == i'], ['index', 'overflow', 'index', 'assert rows[1][2] == 0'])!
}

fn test_patterns_above_the_values_of_the_subject() ! {
	expect('fn check(c u8) int {
	r := match c {
		0xfeff, 0x20 { 1 }
		else { 2 }
	}
	assert r == 1 || c != 0x20
	assert r == 2
	return r
}',
		['assert r == 1 || c != 0x20'], ['assert r == 2'])!
}
