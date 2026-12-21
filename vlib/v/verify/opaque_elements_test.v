module verify

import os

// String fields of unmodeled struct values, typed elements of abstract array
// results, methods of array aliases and `str` of builtin scalar arrays.

fn elements_config() ?SolverConfig {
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

fn element_statuses(program Program, name string, config SolverConfig) ![]Status {
	mut result := []Status{}
	for goal in program.obligations.filter(it.function_name == name
		&& it.description.starts_with('assertion')) {
		result << check(goal, config)!.status
	}
	return result
}

fn elements_program(main_source string) !Program {
	return generate_sources([
		SourceFile{
			file:        'm/m.v'
			module_name: 'm'
			source:      'module m
pub type Buf = []u8
pub fn (mut b Buf) push(x u8) {
	b << x
}
pub fn parts(s string) []string {
	return [s]
}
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

fn test_string_fields_split_elements_aliases_and_array_str_are_checked() ! {
	config := elements_config() or { return }
	program := elements_program("struct Attr {
	name string
}
struct Field {
	attrs []Attr
}
fn fields(field Field, k int) {
	mut n := 0
	for attr in field.attrs {
		if attr.name == 'x' {
			n++
		}
	}
	assert k == k
}
fn parts(s string, k int) {
	mut n := 0
	for w in m.parts(s) {
		if w.len > 0 {
			n++
		}
	}
	assert k == k
}
fn alias(mut b m.Buf, a []int) {
	k := a.len
	b.push(1)
	_ := a.str()
	assert k == a.len
}
")!
	for name in ['fields', 'parts', 'alias'] {
		assert program.skipped.all(it.function_name != name), program.skipped.str()
		assert element_statuses(program, name, config)! == [Status.proved], name
	}
}

fn test_fresh_strings_and_alias_methods_are_not_trusted() ! {
	config := elements_config() or { return }
	for label, source in {
		'two reads of a string field': 'struct Attr {
	name string
}
fn check(attrs []Attr) {
	for a in attrs {
		assert a.name.len == 0
	}
}
'
		'alias method writes':         'fn check(mut b m.Buf) {
	if b.len == 0 {
		return
	}
	x := b[0]
	b.push(1)
	assert b.len == 1
	assert b[0] == x
}
'
	} {
		program := elements_program(source)!
		for status in element_statuses(program, 'check', config)! {
			assert status != .proved, label
		}
	}
}

const alias_chain_cases = {
	'sort of an alias of an alias': 'type A = []int
type B = A
fn (mut a A) sort() {
	a << 9
}
fn check(mut b B) {
	n := b.len
	b.sort()
	assert b.len == n
}
'
	'interpolated alias with str':  "type Ints = []int
fn (x Ints) str() string {
	unsafe {
		mut p := &int(x.data)
		*p = 99
	}
	return ''
}
fn check(x Ints) {
	if x.len > 0 {
		old := x[0]
		_ := '\${x}'
		assert x[0] == old
	}
}
"
}

fn test_alias_chains_and_alias_str_methods_are_not_trusted() ! {
	config := elements_config() or { return }
	for label, source in alias_chain_cases {
		program := generate_partial('aliases.v', source, 64)!
		for status in element_statuses(program, 'check', config)! {
			assert status != .proved, label
		}
	}
}
