module verify

import os

// Type aliases of builtin types, field attributes and structs of other
// modules named through an import alias.

const alias_sources = [
	SourceFile{
		file:          'clock/clock.v'
		module_name:   'clock'
		is_dependency: true
		source:        "module clock
pub type Duration = i64
pub struct Moment {
pub:
	unix i64
	year int @[json: 'y']
}
pub fn (d Duration) str() string { return '' }
"
	},
	SourceFile{
		file:        'main.v'
		module_name: 'main'
		imports:     {
			'c': 'clock'
		}
		source:      'import clock as c
type Ids = []int
type Count = u8
fn year_of(m c.Moment) int { return m.year + 1 }
fn later(d c.Duration) c.Duration {
	if d > 1000 || d < -1000 { return 0 }
	return d * 2
}
fn first(ids Ids) int {
	if ids.len > 0 { return ids[0] }
	return 0
}
fn bump(n Count) Count { return n + 1 }
fn text(d c.Duration) int { return d.str().len }
'
	},
]

fn test_aliases_field_attributes_and_imported_structs() ! {
	program := generate_sources(alias_sources, 64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert program.obligations.any(it.function_name == 'year_of'
		&& it.description.contains('addition'))
	assert program.obligations.any(it.function_name == 'first'
		&& it.description.contains('in bounds'))
	// `Count` is `u8` and gets the same obligations as `u8`.
	assert program.obligations.any(it.function_name == 'bump' && it.description.contains('overflow'))
}

fn struct_alias_solver() ?SolverConfig {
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

fn test_struct_alias_layout_and_method_dispatch() ! {
	config := struct_alias_solver() or { return }
	source := 'struct Item {
mut:
	value int = 4
	weight f64
}
type Copy = Item
type Entry = Copy
struct Owner {
mut:
	child Entry
}
fn (i Item) code() int { return 1 }
fn (c Copy) code() int { return 2 }
fn (i Item) number() int { return i.value }
fn make(v int) Copy
	ensures result.value == v
{ return Copy{value: v} }
fn use_alias(c Copy) {
	assert c.code() == 2
	assert c.number() == c.value
	assert make(7).code() == 2
	mut o := Owner{}
	assert o.child.number() == 4
	assert o.child.code() == 2
	o.child.value = 9
	saved := o.child
	o.child.value = 10
	assert saved.value == 9
	assert saved.code() == 2
	e := Entry{3, 0.25}
	assert e.value == 3
	updated := Entry{...e, value: 8}
	assert updated.weight == 0.25
	assert updated.number() == 8
	assert updated.code() == 2
}
fn wrong_method(c Copy) { assert c.code() == 1 }
fn wrong_default() { assert Copy{}.value == 0 }
struct Bounds {
	lo int
	hi int
} invariant lo <= hi
type Interval = Bounds
fn invalid(lo int, hi int) { _ := Interval{lo: lo, hi: hi} }'
	for bits in [32, 64] {
		program := generate_partial('aliases.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.filter(it.function_name == 'use_alias'
			&& it.description.starts_with('assertion')).len == 11
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				failures << goal.function_name
			} else {
				assert result.status == .proved, '${bits}: ${goal.description}: ${result.detail}'
			}
		}
		failures.sort()
		assert failures == ['invalid', 'wrong_default', 'wrong_method']
	}
}

fn test_imported_struct_alias_uses_its_own_imports() ! {
	config := struct_alias_solver() or { return }
	program := generate_sources([
		SourceFile{
			file:          'model/item.v'
			module_name:   'model'
			is_dependency: true
			source:        'module model
pub struct Item {
pub:
	value int = 4
}
pub fn (i Item) number() int { return i.value }
pub fn (i Item) code() int { return 1 }'
		},
		SourceFile{
			file:          'api/api.v'
			module_name:   'api'
			is_dependency: true
			imports:       {
				'm': 'model'
			}
			source:        'module api
import model as m
pub type Copy = m.Item
pub fn (c Copy) code() int { return 2 }'
		},
		SourceFile{
			file:        'main.v'
			module_name: 'main'
			imports:     {
				'a': 'api'
			}
			source:      'module main
import api as a
type Entry = a.Copy
struct Item { value int = 42 }
fn main() {
	e := Entry{}
	assert e.value == 4
	assert e.number() == 4
	assert e.code() == 2
}'
		},
	], 64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert program.obligations.len == 3
	for goal in program.obligations {
		assert check(goal, config)!.status == .proved, goal.description
	}
}

fn test_struct_alias_operator_dispatch_and_derived_comparisons() ! {
	config := struct_alias_solver() or { return }
	source := 'struct Item {
	key int
	tag int
}
type Code = Item
fn (a Item) == (b Item) bool { return a.tag == b.tag }
fn (a Item) < (b Item) bool { return a.tag > b.tag }
fn (a Item) + (b Item) Item { return Item{key: b.key, tag: a.tag} }
fn (a Code) == (b Code) bool { return a.key == b.key }
fn (a Code) < (b Code) bool { return a.key < b.key }
fn (a Code) + (b Code) Code { return Code{key: a.key, tag: b.tag} }
fn compare(a Code, b Code) {
	assert (a == b) == (a.key == b.key)
	assert (a != b) == (a.key != b.key)
	assert (a < b) == (a.key < b.key)
	assert (a <= b) == (a.key <= b.key)
	assert (a > b) == (a.key > b.key)
	assert (a >= b) == (a.key >= b.key)
	c := a + b
	assert c.key == a.key
	assert c.tag == b.tag
	mut copy := a
	copy += b
	assert copy.tag == b.tag
}
fn original(a Item, b Item) {
	assert (a == b) == (a.tag == b.tag)
	assert (a <= b) == (a.tag >= b.tag)
	c := a + b
	assert c.key == b.key
	assert c.tag == a.tag
}
fn wrong_order() {
	a := Code{1, 2}
	b := Code{2, 1}
	assert a > b
}
fn wrong_field() {
	a := Code{1, 2}
	b := Code{1, 3}
	assert a != b
}
fn wrong_result() {
	a := Code{1, 2}
	b := Code{2, 3}
	c := a + b
	assert c.key == b.key
}'
	for bits in [32, 64] {
		program := generate_partial('operators.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.len == 16
		for goal in program.obligations {
			expected := if goal.function_name.starts_with('wrong_') {
				Status.disproved
			} else {
				Status.proved
			}
			assert check(goal, config)!.status == expected, '${bits}: ${goal.function_name}: ${goal.description}'
		}
	}
}

fn test_struct_operator_operands_and_unresolved_alias_equality() ! {
	config := struct_alias_solver() or { return }
	source := 'struct Item {
	key int
	tag int
}
type Code = Item
type Other = Code
fn (a Item) == (b Item) bool { return a.key == b.key }
fn make(key int) Item
	requires key >= 0
	ensures result.key == key
{
	return Item{key: key}
}
fn compare() {
	assert make(1) == make(1)
}
fn wrong_inheritance() {
	a := Other{1, 10}
	b := Other{1, 20}
	assert a == b
}'
	for bits in [32, 64] {
		program := generate_partial('operands.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		// The comparison checks each operand precondition once, then the assertion.
		assert program.obligations.filter(it.function_name == 'compare').len == 3
		assert program.obligations.filter(it.function_name == 'wrong_inheritance').len == 1
		for goal in program.obligations {
			expected := if goal.function_name == 'wrong_inheritance' {
				Status.disproved
			} else {
				Status.proved
			}
			assert check(goal, config)!.status == expected, '${bits}: ${goal.function_name}: ${goal.description}'
		}
	}
}
