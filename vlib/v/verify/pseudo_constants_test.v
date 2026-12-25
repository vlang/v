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
