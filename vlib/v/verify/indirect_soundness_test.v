module verify

import os

// Programs whose assertions fail when they run: aliases that a wrapper hides,
// errors returned as unmodeled values, and calls that would leave a
// precondition, a range or an invariant unchecked.

fn indirect_config() ?SolverConfig {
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

// expect_no_proof fails when `check` has an assertion that is proved. The
// function can also be skipped.
fn expect_no_proof(label string, source string, config SolverConfig) ! {
	program := generate_partial('indirect.v', source, 64)!
	goals := program.obligations.filter(it.function_name == 'check'
		&& it.description.starts_with('assertion'))
	assert goals.len > 0 || program.skipped.any(it.function_name == 'check'), label
	for goal in goals {
		assert check(goal, config)!.status != .proved, label
	}
}

fn test_wrapped_arrays_keep_their_aliases() ! {
	config := indirect_config() or { return }
	for label, value in {
		'parentheses':    '(a)'
		'unsafe':         'unsafe { a }'
		'nested':         '(unsafe { (a) })'
		'compile time':   '\$if special ? { a } \$else { a }'
		'decided branch': '\$if native { [1, 2] } \$else { a }'
		'handler':        'missing() or { a }'
	} {
		expect_no_proof('copy of ${label}', 'fn missing() ?[]int { return none }
fn check() {
	mut a := [1, 2]
	b := ${value}
	a[0] = 9
	assert b.len != 2 || b[0] == 1
}
',
			config)!
		expect_no_proof('argument ${label}', 'fn missing() ?[]int { return none }
fn C.fill(p voidptr)
fn write(x []int) { C.fill(x.data) }
fn check() {
	mut a := [1, 2]
	write(${value})
	assert a[0] == 1
}
',
			config)!
		expect_no_proof('result of ${label}', 'fn missing() ?[]int { return none }
fn same(x []int) []int { return x }
fn check() {
	mut a := [1, 2]
	b := same(${value})
	if b.len == 0 { return }
	old := b[0]
	a[0] = old ^ 1
	assert b[0] == old
}
',
			config)!
	}
}

fn test_compile_time_values_keep_the_type_of_their_branch() ! {
	program := generate_partial('types.v', 'fn mixed() int {
	z := \$if special ? { u8(5) } \$else { 3 }
	return int(~z)
}
fn same() u8 {
	return \$if special ? { u8(5) } \$else { u8(3) }
}
', 64)!
	assert program.skipped.len == 0, program.skipped.str()
	config := indirect_config() or { return }
	expect_no_proof('type of a branch', 'fn check() {
	z := \$if special ? { u8(5) } \$else { 3 }
	assert int(~z) == -4
}
',
		config)!
}

fn test_unmodeled_payloads_can_be_errors() ! {
	config := indirect_config() or { return }
	for label, body in {
		'error struct': 'fn payload() !Foo {
	return MyErr{ n: 3 }
}
fn failed() bool {
	payload() or { return true }
	return false
}
'
		'option field': 'struct Holder {
	maybe ?Foo
}
fn payload(h Holder) ?Foo {
	return h.maybe
}
fn C.holder() Holder
fn failed() bool {
	payload(C.holder()) or { return true }
	return false
}
'
	} {
		source := 'struct Foo {
	m map[string]int
}
struct MyErr {
	Error
	n int
}
${body}fn check() {
	assert !failed()
}
'
		expect_no_proof(label, source, config)!
	}
	// A value of exactly the payload type still succeeds.
	program := generate_partial('success.v', 'struct Foo {
	m map[string]int
}
fn payload(f Foo) !Foo {
	return f
}
fn succeeds(x int, f Foo) bool
	ensures result
{
	payload(f) or { return false }
	return true
}
',
		64)!
	assert program.skipped.len == 0, program.skipped.str()
	goals := program.obligations.filter(it.function_name == 'succeeds')
	assert goals.len > 0
	for goal in goals {
		assert check(goal, config)!.status == .proved
	}
}

fn test_a_parameter_can_shadow_an_error_function() ! {
	config := indirect_config() or { return }
	expect_no_proof('shadowed', 'fn fail(s string) IError { return error(s) }
fn run(fail fn (string) int) !int {
	return fail("x")
}
fn check(f fn (string) int) {
	x := run(f) or { 12345 }
	assert x == 12345
}
',
		config)!
}

fn test_unchecked_preconditions_and_generic_types_rule_out_abstract_calls() ! {
	program := generate_partial('requires.v', 'struct R {
mut:
	x int
} invariant x > 0
struct Holder[T] {
	f fn (T) int = unsafe { nil }
}
struct Defaults {
	f fn (int) int = needs
}
fn needs(x int) int
	requires x < 100
{
	return x
}
fn skipped_needs(x int) int
	requires x < 100
{
	again: unsafe { goto again }
	return x
}
fn generic(h Holder[R]) int {
	mut r := R{ x: 1 }
	r.x = 0
	return h.f(r)
}
fn default_field() int {
	return Defaults{}.f(500)
}
fn direct() int {
	return skipped_needs(500)
}
',
		64)!
	for name in ['generic', 'default_field', 'direct'] {
		assert program.skipped.any(it.function_name == name), name
	}
}

fn test_inactive_signatures_keep_their_checks() ! {
	program := generate_sources([
		SourceFile{
			file:            'fast_d_fast.v'
			module_name:     'main'
			signatures_only: true
			is_inactive:     true
			source:          'module main
type Small = int in 0..10
fn small(x Small) int { return 1 }
fn percent(x Percent) int { return 1 }
fn pre(x int) int
	requires x < 100
{
	return x
}
fn plain(x int) int { return x }
'
		},
		SourceFile{
			file:        'main.v'
			module_name: 'main'
			source:      'module main
type Percent = int in 0..100
fn a(x int) {
	\$if fast ? { small(x) }
}
fn b(x int) {
	\$if fast ? { percent(x) }
}
fn c(x int) {
	\$if fast ? { pre(x) }
}
fn d(x int) {
	\$if fast ? { plain(x) }
}
'
		},
	], 64)!
	assert program.skipped.map(it.function_name).sorted() == ['a', 'b', 'c'], program.skipped.str()
}

const checked_types = 'type Percent = int in 0..100
type Pct = Percent
struct R {
mut:
	x int
} invariant x > 0
struct Box[T] {
mut:
	v T
}
fn (b Box[T]) run(f fn (T) int) int { return f(b.v) }
fn (a R) == (b R) bool { return a.x == b.x }
fn (r R) str() string { return "r" }
fn pointed(r &R) int { return r.x }
fn unseen(r R) int {
	m := map[string][]int{}
	return m.len
}
fn unseen_mut(mut r R) int {
	m := map[string][]int{}
	return m.len
}
'

fn test_ranges_and_invariants_hold_where_values_leave_the_model() ! {
	config := indirect_config() or { return }
	program := generate_partial('generic.v', checked_types, 64)!
	assert program.skipped.any(it.function_name.ends_with('.run')), program.skipped.str()
	for label, statement in {
		'operator':       '_ = r == r'
		'interpolation':  "_ = '\${r}'"
		'reference':      '_ = pointed(&r)'
		'abstract call':  '_ = unseen(r)'
		'mut argument':   '_ = unseen_mut(mut r)'
		'boxed value':    '_ := Box[R]{ v: r }'
		'boxed range':    '_ := Box[Pct]{ v: n }'
		'write in a box': 'mut b := Box[R]{ v: R{ x: 1 } }
	b.v.x = 0'
	} {
		source := '${checked_types}fn check(n int) {
	mut r := R{ x: 1 }
	r.x = 0
	${statement}
}
'
		checked := generate_partial('checked.v', source, 64)!
		mut caught := checked.skipped.any(it.function_name == 'check')
		for goal in checked.obligations.filter(it.function_name == 'check'
			&& it.description.starts_with('invariant of R')) {
			if check(goal, config)!.status == .disproved { caught = true }
		}
		assert caught, label
	}
}
