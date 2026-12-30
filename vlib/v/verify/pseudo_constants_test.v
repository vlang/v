module verify

import os

// Pseudo variables such as `@FN`, constants of imported modules and immutable
// arrays of unmodeled elements beside `mut` parameters.

fn pseudo_config() ?SolverConfig {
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

fn pseudo_statuses(program Program, name string, config SolverConfig) ![]Status {
	mut result := []Status{}
	for goal in program.obligations.filter(it.function_name == name
		&& it.description.starts_with('assertion')) {
		result << check(goal, config)!.status
	}
	return result
}

fn pseudo_program(main_source string) !Program {
	return generate_sources([
		SourceFile{
			file:          'm/m.v'
			module_name:   'm'
			is_dependency: true
			source:        'module m
pub const unit = 1000 * base
const base = 1000
'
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

fn test_pseudo_variables_module_constants_and_read_only_arrays() ! {
	config := pseudo_config() or { return }
	program := pseudo_program('struct Cmd {
mut:
	subs []Cmd
	n    int
}
fn names() {
	name := @FN
	assert name.len >= 0
}
fn units() {
	assert m.unit == 1000000
}
fn (mut c Cmd) add(cmds []Cmd) {
	k := c.n
	c.subs << Cmd{}
	assert c.n == k && cmds.len >= 0
}
')!
	for name in ['names', 'units', 'Cmd.add'] {
		assert program.skipped.all(it.function_name != name), program.skipped.str()
		statuses := pseudo_statuses(program, name, config)!
		assert statuses.len > 0 && statuses.all(it == .proved), name
	}
}

fn test_pseudo_variable_text_and_modeled_aliases_are_not_trusted() ! {
	config := pseudo_config() or { return }
	program := pseudo_program("fn check() {
	assert @FN == 'check'
}
")!
	for status in pseudo_statuses(program, 'check', config)! {
		assert status != .proved
	}
	aliased := generate_partial('alias.v', 'fn check(mut a []int, b []int) {
	if a.len > 0 && b.len > 0 {
		old := b[0]
		a[0] = 1
		assert b[0] == old
	}
}
', 64)!
	statuses := aliased.obligations.filter(it.description.starts_with('assertion')).map(check(it,
		config)!.status)
	assert statuses.len > 0 && statuses.all(it != .proved)
}

fn test_blocked_imported_constants_do_not_read_local_globals() ! {
	config := pseudo_config() or { return }
	program := generate_sources([
		SourceFile{
			file:          'm/m.v'
			module_name:   'm'
			is_dependency: true
			source:        'module m
@[deprecated]
pub const k = 1000
'
		},
		SourceFile{
			file:        'main.v'
			module_name: 'main'
			imports:     {
				'm': 'm'
			}
			source:      '@[has_globals]
module main
import m
__global k u8
fn check() {
	assert m.k <= 255
}
'
		},
	], 64)!
	for status in pseudo_statuses(program, 'check', config)! {
		assert status != .proved
	}
}

fn test_named_float_operands_use_the_initializer_precision() ! {
	config := pseudo_config() or { return }
	sources := [
		SourceFile{
			file:          'amounts/numbers.v'
			module_name:   'amounts'
			is_dependency: true
			source:        'module amounts
const base = 0.1
pub const decimal = base
pub const typed = f64(base)'
		},
		SourceFile{
			file:        'main.v'
			module_name: 'main'
			imports:     {
				'amounts': 'amounts'
			}
			source:      'import amounts
const base = f64(0.1)
const decimal = 0.1
const alias_decimal = decimal
const high = 16777217.0
const tiny = 1.0e-50
const wide_tiny = f64(tiny)
const derived = decimal + 0.0
fn values() {
	x := f32(0.1)
	assert x == decimal
	assert alias_decimal == x
	assert x > base
	assert x == amounts.decimal
	assert amounts.typed < x
	assert -x == -decimal
	assert x - decimal == f32(0)
	assert x - base > 0.0
	assert x + (decimal + decimal) == f32(0.3)
	assert high == f32(16777216)
	sum := x + decimal
	assert sum == 0.2
}
fn safe(x f32) f64 {
	return x / wide_tiny
}
fn unsafe_divisor(x f32) f32 {
	return x / tiny
}
fn wrong_wide() {
	x := f32(0.1)
	assert x == amounts.typed
}
fn wrong_narrow() {
	x := f32(0.1)
	assert x != decimal
}
fn intermediate() {
	x := f32(0.1)
	assert x + decimal == 0.2
}
fn wrong_alias() {
	x := f32(0.1)
	assert x + alias_decimal == 0.2
}
fn computed() {
	x := f32(0.1)
	assert x == derived
}'
		},
	]
	for bits in [32, 64] {
		program := generate_sources(sources, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.filter(it.description.starts_with('assertion:')).len == 16
		assert program.obligations.filter(it.description.starts_with('floating-point divisor is nonzero:')).len == 2
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				failures << goal.function_name
			} else {
				assert result.status == .proved, '${bits}: ${goal.function_name}: ${goal.description}: ${result.detail}'
			}
		}
		failures.sort()
		assert failures == ['computed', 'unsafe_divisor', 'wrong_alias', 'wrong_narrow', 'wrong_wide']
	}
}

fn test_float_intermediate_precision_in_comparisons() ! {
	config := pseudo_config() or { return }
	sources := [
		SourceFile{
			file:          'amounts/amounts.v'
			module_name:   'amounts'
			is_dependency: true
			source:        'module amounts
pub const other = 0.1
pub const shared_decimal = 0.1'
		},
		SourceFile{
			file:        'main.v'
			module_name: 'main'
			imports:     {
				'amounts': 'amounts'
			}
			source:      'module main // The comment is not part of the module name.
import amounts
const tenth = 0.1
const alias_tenth = tenth
const narrow = f32(0.1)
const fifth = 0.2
const half = 0.5
const shared_decimal = 0.1
fn compare(x f32) {
	if x != f32(0.1) { return }
	assert x + tenth > 0.2
	assert 0.2 < tenth + x
	assert x + alias_tenth != fifth
	assert -(x + tenth) < -0.2
	assert x * tenth > 0.01
	assert x / half > 0.2
	assert x + (tenth * 1.0) > tenth + tenth
	assert x + narrow == 0.2
	assert x + amounts.other == 0.2
	assert x + tenth == f32(0.2)
	sum := x + tenth
	assert sum == 0.2
}
fn early() {
	x := f32(0.1)
	assert x + tenth == f64(x) + 0.1
}
fn rounded() {
	x := f32(0.1)
	assert x + tenth == 0.2
}
fn collision() {
	x := f32(0.1)
	assert x + shared_decimal > 0.2
}
fn unordered(x f32) {
	if x != x { assert x + tenth <= 0.2 }
}'
		},
	]
	for bits in [32, 64] {
		program := generate_sources(sources, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.len == 16
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				failures << goal.function_name
			} else {
				assert result.status == .proved, '${bits}: ${goal.function_name}: ${goal.description}: ${result.detail}'
			}
		}
		failures.sort()
		assert failures == ['collision', 'early', 'rounded', 'unordered']
	}
}

fn test_main_float_comparisons_use_only_unconditional_imports() ! {
	config := pseudo_config() or { return }
	for bits in [32, 64] {
		for conditional in [false, true] {
			source := if conditional {
				r'module main
$if extra ? {
	import amounts as nums
}
fn use_import() {
	$if extra ? { println(nums.tenth) }
}'
			} else {
				'module main
import amounts as nums
fn use_import() { println(nums.tenth) }'
			}
			program := generate_sources([
				SourceFile{
					file:          'units/values.v'
					module_name:   'units'
					is_dependency: true
					source:        'module units
pub const step = f64(0.9)'
				},
				SourceFile{
					file:          'fees/values.v'
					module_name:   'fees'
					is_dependency: true
					source:        'module fees
pub const charge = 0.9'
				},
				SourceFile{
					file:          'amounts/values.v'
					module_name:   'amounts'
					is_dependency: true
					imports:       {
						'u':    'units'
						'fees': 'fees'
					}
					source:        r'module amounts
import units as u
$if surcharge ? {
	import fees
}
pub fn show_charge() {
	$if surcharge ? { println(fees.charge) }
}
pub const tenth = u.step
const signed = "other type"'
				},
				SourceFile{
					file:        'imports.v'
					module_name: 'main'
					imports:     {
						'nums': 'amounts'
					}
					source:      source
				},
				SourceFile{
					file:        'main.v'
					module_name: 'main'
					source:      'module main
const tenth = 0.1
const signed = -0.1
const unique = tenth
const step = 0.1
const charge = 0.1
fn indirect() {
	x := f32(0.1)
	assert x + step == 0.2
}
fn wrong_indirect() {
	x := f32(0.1)
	assert x + step > 0.2
}
fn conditional_dependency() {
	x := f32(0.1)
	assert x + charge == 0.2
}
fn narrow() {
	x := f32(0.1)
	assert x + tenth == 0.2
}
fn reverse() {
	x := f32(0.1)
	assert 0.2 == tenth + x
}
fn subtract() {
	x := f32(0.1)
	assert x - signed == 0.2
}
fn wide() {
	x := f32(0.1)
	assert x + tenth > 0.2
}
fn unaffected() {
	x := f32(0.1)
	assert x + unique > 0.2
	assert x + tenth > f64(0.2)
	assert x + tenth == f32(0.2)
}'
				},
			], bits)!
			assert program.skipped.len == 0, program.skipped.str()
			expected := if conditional { Status.disproved } else { Status.proved }
			for name in ['narrow', 'reverse', 'subtract', 'indirect'] {
				assert pseudo_statuses(program, name, config)! == [expected], name
			}
			for name in ['wide', 'wrong_indirect', 'conditional_dependency'] {
				assert pseudo_statuses(program, name, config)! == [.disproved], name
			}
			assert pseudo_statuses(program, 'unaffected', config)! == [.proved, .proved, .proved]
		}
	}
}

fn test_imported_alias_comparison_uses_caller_scope_after_rounding() ! {
	config := pseudo_config() or { return }
	sources := [
		SourceFile{
			file:            'builtin/hidden.v'
			module_name:     'builtin'
			signatures_only: true
			source:          r'module builtin
const hidden = 0.8
const count = 24
const whole = 0.8
const computed = 0.2 + 0.6
const unresolved = hidden + 0.1
const repeated = 0.8
$if extra ? {
	const conditional = 0.8
}'
		},
		SourceFile{
			file:            'builtin/other.v'
			module_name:     'builtin'
			signatures_only: true
			source:          'module builtin
const repeated = 0.8'
		},
		SourceFile{
			file:          'amounts/values.v'
			module_name:   'amounts'
			is_dependency: true
			source:        'module amounts
const unit = 0.1
pub const copied = unit
pub const chained = copied
const rate = 0.1
pub const decimal = rate
const whole = 0.1
pub const integer_copy = whole
const hidden = 0.1
pub const indirect = hidden
const count = 0.1
pub const counted = count
pub const mixed = count + 0.0
const computed = 0.1
pub const expression = computed
const unresolved = 0.1
pub const indirect_sum = unresolved
const repeated = 0.1
pub const duplicate = repeated
const conditional = 0.1
pub const optional = conditional'
		},
		SourceFile{
			file:        'main.v'
			module_name: 'main'
			imports:     {
				'a': 'amounts'
			}
			source:      'import amounts as a
const factor = 0.3
const copied = factor
const rate = f32(0.3)
const whole = 3
fn compare(x f32) {
	if x != f32(0.1) { return }
	assert x + a.copied > 0.2
	assert 0.2 < a.copied + x
	assert x + a.chained == 0.2
	assert x + a.chained != 0.4
	assert x + a.decimal > 0.2
	assert x + a.integer_copy > 0.2
	assert x + a.copied == f64(f32(0.2))
	assert x + a.copied != f64(x) + 0.1
}
fn builtin_literals() {
	x := f32(0.1)
	assert x + a.indirect == 0.2
	assert 0.2 == a.indirect + x
	assert x + a.counted > 0.2
	narrow := x + a.indirect
	wide := x + a.counted
	mixed := x + a.mixed
	assert mixed == 0.2
	assert mixed > f64(0.2)
	assert narrow == 0.2
	assert wide > 0.2
	assert x + a.expression == 0.2
	sum := x + a.expression
	assert sum == 0.2
}
fn unavailable() {
	x := f32(0.1)
	assert x + a.indirect_sum == 0.2
	assert x + a.duplicate == 0.2
	assert x + a.optional == 0.2
}
fn wrong_scope() {
	x := f32(0.1)
	assert x + a.copied == 0.2
}
fn wrong_builtin() {
	x := f32(0.1)
	assert x + a.indirect > 0.2
}
fn wrong_storage() {
	x := f32(0.1)
	sum := x + a.indirect
	assert sum > 0.2
}'
		},
	]
	for bits in [32, 64] {
		program := generate_sources(sources, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		statuses := pseudo_statuses(program, 'compare', config)!
		assert statuses.len == 8 && statuses.all(it == .proved), statuses.str()
		literals := pseudo_statuses(program, 'builtin_literals', config)!
		assert literals.len == 9 && literals.all(it == .proved), literals.str()
		unavailable := pseudo_statuses(program, 'unavailable', config)!
		assert unavailable.len == 3 && unavailable.all(it == .disproved), unavailable.str()
		for name in ['wrong_scope', 'wrong_builtin', 'wrong_storage'] {
			assert pseudo_statuses(program, name, config)! == [.disproved], name
		}
	}
}

fn test_imported_float_alias_with_integer_and_typed_initializers() ! {
	config := pseudo_config() or { return }
	sources := [
		SourceFile{
			file:            'builtin/values.v'
			module_name:     'builtin'
			signatures_only: true
			source:          'module builtin
const mask = u32(255)
const block_size = 64 * 1024
const offset = -3
const capacity = 1 << 4
const scale = 0.8
const shadowed = u32(23)'
		},
		SourceFile{
			file:          'amounts/values.v'
			module_name:   'amounts'
			is_dependency: true
			source:        'module amounts
const mask = 0.1
const block_size = 0.1
const offset = 0.1
const capacity = 0.1
const shadowed = 0.1
const scale = 3
pub const factor = scale
pub const copied = mask
pub const product = block_size
pub const signed_sum = offset + 0.0
pub const typed_sum = mask + 0.0
pub const shifted_sum = capacity + 0.0
pub const collision = shadowed'
		},
		SourceFile{
			file:        'main.v'
			module_name: 'main'
			imports:     {
				'a': 'amounts'
			}
			source:      'import amounts as a
const shadowed = f64(0.3)
const scale = f64(0.7)
fn check() {
	x := f32(0.1)
	assert x + a.copied > 0.2
	assert 0.2 < a.product + x
	narrow := x + a.signed_sum
	wide := x + a.typed_sum
	shifted := x + a.shifted_sum
	assert narrow == 0.2
	assert wide > 0.2
	assert shifted > 0.2
}
fn wrong_mixed() {
	x := f32(0.1)
	sum := x + a.signed_sum
	assert sum > 0.2
}
fn wrong_comparison() {
	x := f32(0.1)
	assert x + a.collision > 0.2
}
fn wrong_storage() {
	x := f32(0.1)
	sum := x + a.collision
	assert sum > 0.2
}
fn wrong_division() {
	v := a.factor
	assert v / 2 == 1
}
fn wrong_copy() {
	v := a.collision
	assert v > 0.0
}'
		},
	]
	for bits in [32, 64] {
		program := generate_sources(sources, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		statuses := pseudo_statuses(program, 'check', config)!
		assert statuses.len == 5 && statuses.all(it == .proved), statuses.str()
		for name in ['wrong_mixed', 'wrong_comparison', 'wrong_storage', 'wrong_copy', 'wrong_division'] {
			assert pseudo_statuses(program, name, config)! == [.disproved], name
		}
	}
}

fn test_shadowed_builtin_constant_alias_requires_matching_numeric_types() ! {
	config := pseudo_config() or { return }
	sources := [
		SourceFile{
			file:            'builtin/values.v'
			module_name:     'builtin'
			signatures_only: true
			source:          'module builtin
const count = 2 * 12
const delta = -3
const mask = u32(255)
const factor = 0.8
const bits = u32(1)
const limit = u32(1)
const shifted = 1 << 3'
		},
		SourceFile{
			file:          'amounts/values.v'
			module_name:   'amounts'
			is_dependency: true
			source:        'module amounts
const count = 14
const delta = int(-5)
const mask = (u32(49))
const factor = f64(0.1)
const bits = i32(-1)
const limit = u64(4294967297)
const shifted = f64(0.25)
pub const tenth = 0.1
pub const size = count
pub const total = size + delta
pub const copied = mask
pub const rate = factor
pub const signed = bits
pub const large = limit
pub const fractional = shifted'
		},
		SourceFile{
			file:        'main.v'
			module_name: 'main'
			imports:     {
				'a': 'amounts'
			}
			source:      'import amounts as a
const count = 123
const delta = 100
const mask = f64(0.5)
const factor = 0.3
const bits = u32(3)
const limit = u32(4)
const shifted = u32(1)
fn check() {
	assert a.size == 14
	assert a.total == 9
	v := a.copied
	assert v == u32(49)
	assert v / 2 == 24
	assert a.rate == 0.1
	x := f32(0.1)
	assert x != a.rate
	y := f32(0.2)
	assert y == a.tenth + 0.1
	assert a.tenth + 0.1 == y
	assert x + a.rate == 0.2
	assert f64(x) + 0.1 != a.rate + x
	exact := x + a.rate == f64(x) + 0.1
	assert exact
	sum := x + a.rate
	assert sum == 0.2
}
fn wrong_capture() {
	x := f32(0.1)
	assert x + a.rate == f64(x) + 0.1
}
fn wrong_sign() {
	v := a.signed
	assert v < 0
}
fn wrong_width() {
	v := a.large
	assert v > 100
}
fn wrong_shift() {
	v := a.fractional
	assert v > 0.0
}
fn wrong_owner() {
	assert a.size == count
}'
		},
	]
	for bits in [32, 64] {
		program := generate_sources(sources, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		statuses := pseudo_statuses(program, 'check', config)!
		assert statuses.len == 12 && statuses.all(it == .proved), statuses.str()
		for name in ['wrong_capture', 'wrong_sign', 'wrong_width', 'wrong_shift', 'wrong_owner'] {
			assert pseudo_statuses(program, name, config)! == [.disproved], name
		}
	}
}

fn test_standalone_library_float_intermediate_uses_declared_module() ! {
	config := pseudo_config() or { return }
	program := generate_partial('amounts.v', '/* Library header */
module amounts
const tenth = 0.1
const copy = tenth
pub fn compare() {
	x := f32(0.1)
	assert x + tenth == 0.2
	assert x + copy == 0.2
}', 64)!
	assert program.skipped.len == 0
	assert pseudo_statuses(program, 'compare', config)! == [.proved, .proved]
}

fn test_assertion_temporaries_for_computed_float_constants() ! {
	config := pseudo_config() or { return }
	for bits in [32, 64] {
		for scope in ['main', 'properties'] {
			program := generate_partial('values.v', 'module ${scope}
const tenth = 0.1
const derived = tenth + 0.0
const negative = -tenth
const wide = f64(0.1)
const typed = wide + 0.0
const high = 16777217.0
const large = high * 1.0
const tiny = 1.0e-50
const small = -tiny
const zero = tenth - tenth
fn sum() {
	x := f32(0.1)
	assert x + derived == 0.2
}
fn reversed() {
	x := f32(0.1)
	assert 0.2 == derived + x
}
fn difference() {
	x := f32(0.1)
	assert (x - negative) != f64(x) + 0.1
}
fn product() {
	x := f32(0.1)
	assert x * derived == f32(f64(x) * 0.1)
}
fn full() {
	x := f32(0.1)
	assert x + derived == f64(x) + 0.1
}
fn arithmetic() {
	x := f32(0.1)
	assert x + typed == f64(x) + 0.1
	assert f32(16777216) - large == -1.0
	assert f32(0) / small == 0.0
}
fn unsafe_divisor(x f32) { assert x / zero == 0.0 }
fn unordered(x f32) {
	if x != x { assert x + derived <= 0.2 }
}', bits)!
			assert program.skipped.len == 0, program.skipped.str()
			assert program.obligations.len == 12
			for goal in program.obligations {
				result := check(goal, config)!
				proved := match goal.function_name {
					'sum', 'reversed', 'difference', 'product' { scope == 'properties' }
					'full' { scope == 'main' }
					'arithmetic' { true }
					else { false }
				}
				expected := if proved { Status.proved } else { Status.disproved }
				assert result.status == expected, '${bits}: ${scope}: ${goal.description}: ${result.detail}'
			}
		}
	}
}

fn test_assertion_temporaries_follow_qualified_main_constants() ! {
	config := pseudo_config() or { return }
	for bits in [32, 64] {
		program := generate_sources([
			SourceFile{
				file:          'amounts/values.v'
				module_name:   'amounts'
				is_dependency: true
				source:        'module amounts
pub const tenth = 0.9
pub const copied = 0.9
pub const other = 0.9'
			},
			SourceFile{
				file:        'main.v'
				module_name: 'main'
				imports:     {
					'amounts': 'amounts'
				}
				source:      'module main
import amounts
const tenth = 0.1
const derived = tenth + 0.0
const copied = derived
const plain = 0.1
const other = plain + 0.0
fn compare() {
	x := f32(0.1)
	assert amounts.tenth == 0.9
	assert x + derived > 0.2
	assert x + copied == 0.2
	assert x + other > 0.2
}'
			},
		], bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert pseudo_statuses(program, 'compare', config)! == [.proved, .proved, .proved, .proved]
	}
}

fn test_comparisons_keep_computed_float_arithmetic_unrounded() ! {
	config := pseudo_config() or { return }
	for bits in [32, 64] {
		for scope in ['main', 'properties'] {
			program := generate_partial('values.v', 'module ${scope}
const tenth = 0.1
const derived = tenth + 0.0
const minus = -tenth
const zero = tenth - tenth
fn compare(x f32) {
	if x != f32(0.1) { return }
	exact := x + derived == f64(x) + 0.1
	paired := (x - minus) == derived + x
	direct := f32(0.1) + derived < f32(0.2)
	product := x * derived != f32(f64(x) * 0.1)
	if x + derived == 0.2 { assert false }
	assert exact
	assert paired
	assert direct
	assert product
}
fn literal() {
	x := f32(0.1)
	below := 0.2 > x + derived
	assert below
}
fn unordered(x f32) {
	if x != x {
		equal := x + derived == derived + x
		assert equal
	}
}
fn unsafe_divisor(x f32) bool { return x / zero == 0.0 }', bits)!
			assert program.skipped.len == 0, program.skipped.str()
			assert program.obligations.len == 8
			for goal in program.obligations {
				result := check(goal, config)!
				proved := goal.function_name == 'compare'
					|| (goal.function_name == 'literal' && scope == 'properties')
				expected := if proved { Status.proved } else { Status.disproved }
				assert result.status == expected, '${bits}: ${scope}: ${goal.description}: ${result.detail}'
			}
		}
	}
}

fn test_imported_computed_float_comparisons_and_assertion_temporaries() ! {
	config := pseudo_config() or { return }
	for bits in [32, 64] {
		program := generate_sources([
			SourceFile{
				file:          'amounts/values.v'
				module_name:   'amounts'
				is_dependency: true
				source:        'module amounts
pub const tenth = 0.1
pub const derived = tenth + 0.0
pub const copied = derived'
			},
			SourceFile{
				file:        'main.v'
				module_name: 'main'
				imports:     {
					'amounts': 'amounts'
				}
				source:      'module main
import amounts
const tenth = f64(0.3)
const derived = tenth + 0.0
fn compare() {
	x := f32(0.1)
	exact := x + amounts.derived == f64(x) + 0.1
	below := x + amounts.derived < (0.1 + 0.1)
	above := x + amounts.copied > 0.2
	assert exact
	assert below
	assert above
	assert x + amounts.derived == 0.2
}
fn wrong_capture() {
	x := f32(0.1)
	assert x + amounts.derived > 0.2
}
fn wrong_comparison() {
	x := f32(0.1)
	rounded := x + amounts.derived == 0.2
	assert rounded
}'
			},
		], bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert pseudo_statuses(program, 'compare', config)! == [.proved, .proved, .proved, .proved]
		assert pseudo_statuses(program, 'wrong_capture', config)! == [.disproved]
		assert pseudo_statuses(program, 'wrong_comparison', config)! == [.disproved]
	}
}

fn test_computed_float_constants_keep_precision_before_storage() ! {
	config := pseudo_config() or { return }
	for bits in [32, 64] {
		program := generate_sources([
			SourceFile{
				file:          'amounts/numbers.v'
				module_name:   'amounts'
				is_dependency: true
				source:        'module amounts
pub const tenth = 0.1
pub const twice = tenth + tenth'
			},
			SourceFile{
				file:        'main.v'
				module_name: 'main'
				imports:     {
					'amounts': 'amounts'
				}
				source:      'import amounts
const tenth = 0.1
const plain = tenth
const derived = tenth + 0.0
const alias = derived
const negative = -tenth
const grouped = (tenth)
const imported = amounts.tenth
const tiny = 1.0e-50
const small = -tiny
const zero = tiny - tiny
fn compare(x f32) {
	assert (x == derived) == (f64(x) == 0.1)
	if x != f32(0.1) { return }
	assert x == plain
	assert x == (tenth + 0.0)
	assert x > grouped
	assert x != imported
	assert x != (alias + 0.0)
	assert negative > -x
	assert amounts.twice < f32(0.2)
}
fn safe(x f32) f32 {
	return x / small
}
fn rounded(x f32) f32 {
	return x / -tiny
}
fn cancelled(x f32) f32 {
	return x / zero
}
fn wrong() {
	assert f32(0.1) == alias
}
fn stored() {
	x := f32(0.1)
	sum := x + derived
	assert sum == f64(x) + 0.1
}
fn unordered(x f32) {
	if x != x { assert x <= derived }
}'
			},
		], bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.len == 14
		for goal in program.obligations {
			result := check(goal, config)!
			expected := if goal.function_name in ['compare', 'safe'] {
				Status.proved
			} else {
				Status.disproved
			}
			assert result.status == expected, '${bits}: ${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_float_signs_preserve_storage_and_comparison_precision() ! {
	config := pseudo_config() or { return }
	for bits in [32, 64] {
		for scope in ['main', 'properties'] {
			program := generate_partial('signs.v', 'module ${scope}
const tenth = 0.1
const derived = tenth + 0.0
const high = 16777217.0
const large = high * 1.0
const zero = tenth - tenth
struct Sample {
	value f32 = +0.1
}
fn check_signs() {
	x := f32(0.1)
	sample := Sample{}
	full := -(f64(x) + 0.1)
	sum := -(x + derived)
	restored := -(-(x + derived))
	mut saved := f32(0)
	saved = -(derived + x)
	exact := -(x + derived) == full
	assert +x == sample.value
	assert x == +tenth
	assert x != +f64(0.1)
	assert sum == -0.2
	assert restored == 0.2
	assert saved == sum
	assert exact
	assert f64(-(x + derived)) == full
	assert f32(-(x + derived)) == sum
	assert -(f32(16777216) - large) == 1.0
}
fn comparison() {
	x := f32(0.1)
	below := -(x + derived) < -0.2
	assert below
}
fn capture() {
	x := f32(0.1)
	assert -(x + derived) == -0.2
}
fn positive() {
	x := f32(0.1)
	assert +(x + derived) == 0.2
}
fn unordered(x f32) {
	if x != x { assert -(x + derived) == -(derived + x) }
}
fn divide(x f32) f32 { return -(x / zero) }
fn negative_zero(x f32) f32 { return x / +(-f32(0)) }', bits)!
			assert program.skipped.len == 0, program.skipped.str()
			assert program.obligations.len == 16
			for goal in program.obligations {
				result := check(goal, config)!
				proved := match goal.function_name {
					'check_signs' { true }
					'comparison' { scope == 'main' }
					'capture', 'positive' { scope == 'properties' }
					else { false }
				}
				expected := if proved { Status.proved } else { Status.disproved }
				assert result.status == expected, '${bits}: ${scope}: ${goal.description}: ${result.detail}'
			}
		}
	}
}

fn test_computed_float_arithmetic_rounds_at_storage() ! {
	config := pseudo_config() or { return }
	source := 'const raw = 0.1
const derived = raw + 0.0
const wide = f64(raw)
const typed = wide + 0.0
const high = 16777217.0
const large = high * 1.0
const tiny = 1.0e-50
const small = -tiny
fn scale(x f32) f32
	requires x == 0.0
	ensures result == 0.0
{
	return x / small
}
fn add(x f32) f64
	requires x == 0.1
	ensures result == f64(x) + 0.1
{
	return x + derived
}
fn values() {
	x := f32(0.1)
	sum := x + derived
	full := x + typed
	diff := f32(16777216) - large
	mut saved := f32(0)
	saved = (derived + x)
	product := x * derived
	assert sum == f32(0.2)
	assert saved == sum
	assert full == f64(x) + 0.1
	assert diff == f32(-1)
	assert product == f32(f64(x) * 0.1)
	assert f64(x + derived) == full
	assert f32(x + derived) == sum
	assert scale(0) == 0
}
fn wrong_sum() {
	x := f32(0.1)
	sum := x + derived
	assert sum == f64(x) + 0.1
}
fn wrong_difference() {
	diff := large - f32(16777216)
	assert diff == 0.0
}
fn wrong_cast() {
	x := f32(0.1)
	assert f64(x + derived) == f64(f32(0.2))
}'
	for bits in [32, 64] {
		program := generate_partial('stored.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.filter(it.description.starts_with('assertion:')).len == 11
		assert program.obligations.filter(it.description.starts_with('postcondition')).len == 2
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				failures << goal.function_name
			} else {
				assert result.status == .proved, '${bits}: ${goal.function_name}: ${goal.description}: ${result.detail}'
			}
		}
		failures.sort()
		assert failures == ['wrong_cast', 'wrong_difference', 'wrong_sum']
	}
}

fn test_imported_float_storage_does_not_assume_the_initializers_scope() ! {
	config := pseudo_config() or { return }
	program := generate_sources([
		SourceFile{
			file:          'amounts/numbers.v'
			module_name:   'amounts'
			is_dependency: true
			source:        'module amounts
const raw = 0.1
pub const derived = raw + 0.0'
		},
		SourceFile{
			file:        'main.v'
			module_name: 'main'
			imports:     {
				'amounts': 'amounts'
			}
			source:      'import amounts
const raw = f64(0.1)
fn check() {
	x := f32(0.1)
	sum := x + amounts.derived
	assert sum == f32(0.2)
}'
		},
	], 64)!
	assert program.skipped.len == 0
	assert pseudo_statuses(program, 'check', config)! == [.disproved]
}

fn test_imported_float_operands_and_local_storage_can_have_different_precision() ! {
	config := pseudo_config() or { return }
	sources := [
		SourceFile{
			file:          'amounts/numbers.v'
			module_name:   'amounts'
			is_dependency: true
			source:        'module amounts
const unitprice = 0.1
pub const copy = unitprice
pub const grouped = (unitprice)
pub const adjusted = unitprice + 0.0
const otherrate = f64(0.1)
pub const typed = otherrate
const missing = 0.1
pub const total = missing + 0.0'
		},
		SourceFile{
			file:        'main.v'
			module_name: 'main'
			imports:     {
				'amt': 'amounts'
			}
			source:      'import amounts as amt
const unitprice = 5
const otherrate = 0.1
const direct = amt.copy
fn check() {
	x := f32(0.1)
	widened := x + amt.copy
	narrowed := x + amt.typed
	grouped := amt.grouped + x
	adjusted := x + amt.adjusted
	saved := x + direct
	total := x + amt.total
	assert widened > 0.2
	assert widened == f64(f32(0.2))
	assert narrowed == f32(0.2)
	assert narrowed != f64(x) + 0.1
	assert 0.1 + f64(x) < narrowed
	assert grouped == f64(x) + 0.1
	assert adjusted == f32(0.2)
	assert saved == f64(x) + 0.1
	assert total == f64(x) + 0.1
}
fn wrong_widened() {
	x := f32(0.1)
	price := x + amt.copy
	assert price == 0.2
}
fn wrong_narrowed() {
	x := f32(0.1)
	price := x + amt.typed
	assert price == f64(x) + 0.1
}'
		},
	]
	for bits in [32, 64] {
		program := generate_sources(sources, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		statuses := pseudo_statuses(program, 'check', config)!
		assert statuses.len == 9 && statuses.all(it == .proved), statuses.str()
		assert pseudo_statuses(program, 'wrong_widened', config)! == [.disproved]
		assert pseudo_statuses(program, 'wrong_narrowed', config)! == [.disproved]
	}
}
