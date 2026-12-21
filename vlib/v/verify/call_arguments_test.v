module verify

import os

// Abstract calls match named `@[params]` fields, omitted trailing parameters,
// variadic tails and explicit generic instantiations to the declared
// signature, and still refresh what the callee can write.

fn call_arguments_config() ?SolverConfig {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		return none
	}
	return SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 5000
	}
}

fn argument_statuses(program Program, name string, config SolverConfig) ![]Status {
	mut result := []Status{}
	for goal in program.obligations.filter(it.function_name == name
		&& it.description.starts_with('assertion')) {
		result << check(goal, config)!.status
	}
	return result
}

const call_arguments_library = 'module m
pub enum Align {
	left
	right
}
@[params]
pub struct Opt {
pub:
	n     int = 3
	align Align
	items []int
}
pub struct P {
pub:
	a int
}
pub fn ext(x int, o Opt) int {
	return o.items.len
}
pub fn var(x int, rest ...[]int) int {
	return rest.len
}
pub fn gen[T](x T) T {
	return x
}
pub struct Lock {
mut:
	held bool
}
pub fn new_lock() &Lock {
	return &Lock{}
}
pub fn (mut l Lock) lock() {
	l.held = true
}
'

fn call_arguments_program(main_source string) !Program {
	return generate_sources([
		SourceFile{
			file:        'm/m.v'
			module_name: 'm'
			source:      call_arguments_library
		},
		SourceFile{
			file:        'main.v'
			module_name: 'main'
			imports:     {
				'm': 'm'
			}
			source:      'import m\n' + main_source
		},
	], 64)!
}

fn test_named_omitted_variadic_and_generic_arguments_are_abstracted() ! {
	config := call_arguments_config() or { return }
	program := call_arguments_program('fn check(x int) {
	k := x
	_ := m.ext(x)
	_ := m.ext(x, n: 4, align: .right)
	_ := m.var(x)
	_ := m.var(x, [1], [2])
	_ := m.gen[m.P](m.P{ a: 1 })
	assert k == x
}
')!
	assert program.skipped.all(it.function_name != 'check'), program.skipped.str()
	assert argument_statuses(program, 'check', config)! == [Status.proved]
}

fn test_arguments_matched_to_parameters_still_escape() ! {
	config := call_arguments_config() or { return }
	for label, source in {
		'named array field':      'fn check(mut a []int) {
	if a.len < 1 {
		return
	}
	x := a[0]
	_ := m.ext(1, items: a)
	assert a[0] == x
}
'
		'variadic array':         'fn check(mut a []int) {
	if a.len < 1 {
		return
	}
	x := a[0]
	_ := m.var(1, [0], a)
	assert a[0] == x
}
'
		'generic array argument': 'fn check(mut a []int) {
	if a.len < 1 {
		return
	}
	x := a[0]
	_ := m.gen[[]int](a)
	assert a[0] == x
}
'
	} {
		program := call_arguments_program(source)!
		for status in argument_statuses(program, 'check', config)! {
			assert status != .proved, label
		}
	}
}

fn test_template_with_a_struct_instantiation_is_not_proved_for_scalars_only() ! {
	config := call_arguments_config() or { return }
	program := generate_partial('template.v', 'struct Big {
	a i64
	b i64
}
fn check[T](x T) T {
	assert sizeof(T) <= 8
	return x
}
fn a() {
	_ := check[int](1)
}
fn b() {
	_ := check[Big](Big{})
}
', 64)!
	for goal in program.obligations.filter(it.function_name == 'check'
		&& it.description.starts_with('assertion')) {
		assert check(goal, config)!.status != .proved
	}
}

fn test_methods_through_reference_fields_with_defaults_are_abstract_calls() ! {
	config := call_arguments_config() or { return }
	program := call_arguments_program('struct Guarded {
mut:
	mu &m.Lock = m.new_lock()
	n  int
}
fn check(mut g Guarded, x int) {
	k := x
	before := g.n
	g.mu.lock()
	assert k == x
	assert g.n == before
}
')!
	assert program.skipped.all(it.function_name != 'check'), program.skipped.str()
	// The lock can point into `g`, so only the unrelated local is kept.
	got := argument_statuses(program, 'check', config)!
	assert got.len == 2 && got[0] == .proved && got[1] != .proved, got.str()
}

const implicit_address_cases = {
	'named argument of a reference receiver': 'fn C.memset(voidptr, int, usize) voidptr
struct Counter {
mut:
	n int
}
@[params]
struct Opts {
	step int = 1
}
fn (c &Counter) add(o Opts) {
	C.memset(c, 1, 4)
}
fn check() {
	c := Counter{}
	c.add(step: 2)
	assert c.n == 0
}
'
	'struct value of a variadic function':    'fn C.memset(voidptr, int, usize) voidptr
struct Counter {
mut:
	n int
}
fn wipe(x &Counter, xs ...int) {
	C.memset(x, 1, 4)
}
fn check() {
	c := Counter{}
	wipe(c)
	assert c.n == 0
}
'
	'struct value of a skipped function':     'struct Counter {
mut:
	n int
}
fn wipe(x &Counter) {
	unsafe {
		mut p := x
		p.n = 5
	}
}
fn check() {
	c := Counter{}
	wipe(c)
	assert c.n == 0
}
'
	'template used as a function value':      'struct Point {
	x int
}
fn (a Point) < (b Point) bool {
	return true
}
fn check[T](a T) bool {
	r := a < a
	assert !r
	return r
}
fn apply(f fn (Point) bool, p Point) bool {
	return f(p)
}
fn run() {
	_ := check[int](3)
	_ := apply(check[Point], Point{1})
}
'
}

fn test_implicit_addresses_and_template_values_are_not_proved() ! {
	config := call_arguments_config() or { return }
	for label, source in implicit_address_cases {
		program := generate_partial('audit.c.v', source, 64)!
		for status in argument_statuses(program, 'check', config)! {
			assert status != .proved, label
		}
	}
}

fn test_public_templates_of_a_module_verified_alone_cover_all_types() ! {
	config := call_arguments_config() or { return }
	// `v verify dir` checks the module `m` as the root; its importers can
	// instantiate any type.
	program := generate_sources([
		SourceFile{
			file:        'm/m.v'
			module_name: 'main'
			source:      'module m
pub fn check[T](a T) bool {
	r := a < a
	assert !r
	return r
}
pub fn use_int() bool {
	return check[int](3)
}
'
		},
	], 64)!
	for status in argument_statuses(program, 'check', config)! {
		assert status != .proved
	}
}
