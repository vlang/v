module eval

import v.parser

fn test_eval_unrelated_constants_do_not_shadow_imported_modules() ! {
	mut e := create()
	mut p := parser.Parser.new(&e.prefs)
	p.parse_text('unrelated/unrelated.v', 'module unrelated\npub const target = 17\npub const value = 99\n')
	p.parse_text('target/target.v', '
module target
pub const value = 5
pub struct Item { pub: number int }
pub fn Item.new() Item { return Item{number: value} }
')
	a := p.parse_text('main.v', '
import target
fn main() {
	assert target.Item.new().number == 5
	assert target.value == 5
}
')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	e.run_files(a)!
}

fn test_eval_unqualified_builtin_calls_and_function_values_across_modules() ! {
	mut e := create()
	mut p := parser.Parser.new(&e.prefs)
	p.parse_text('builtin/helpers.v', '
module builtin
pub fn int_min(a int, b int) int { return if a < b { a } else { b } }
')
	p.parse_text('helper/helper.v', '
module helper
pub fn smaller() int {
	callback := int_min
	return callback(8, 3) + int_min(4, 2)
}
')
	a := p.parse_text('main.v', '
import helper
fn int_min(a int, b int) int { return 99 }
fn main() {
	assert helper.smaller() == 5
	assert int_min(1, 2) == 99
}
')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	e.run_files(a)!
}

fn test_eval_imported_global_references_do_not_capture_caller_locals() ! {
	mut e := create()
	mut p := parser.Parser.new(&e.prefs)
	p.parse_text('storage/storage.v', '
module storage

__global counter int = 1

pub fn pointer() &int {
	return &counter
}

pub fn assign(value int) {
	counter = value
}

pub fn read() int {
	return counter
}
')
	a := p.parse_text('main.v', '
import storage

fn main() {
	mut counter := 99
	pointer := storage.pointer()
	assert pointer == &storage.counter
	unsafe { *pointer = 5 }
	assert counter == 99
	assert storage.read() == 5
	storage.assign(8)
	assert counter == 99
	assert unsafe { *pointer } == 8
	assert storage.counter == 8
}
')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	e.run_files(a)!
}

fn test_eval_imported_global_field_reference_keeps_root_storage_type() ! {
	mut e := create()
	mut p := parser.Parser.new(&e.prefs)
	p.parse_text('storage/storage.v', '
module storage

pub enum Phase {
	idle
	running
}

pub struct Snapshot {
pub mut:
	phase Phase
	count int
}

__global snapshot = Snapshot{phase: .idle, count: 1}

pub fn replace() {
	snapshot = Snapshot{phase: .running, count: 7}
}
')
	a := p.parse_text('main.v', '
import storage

fn main() {
	phase := &storage.snapshot.phase
	count := &storage.snapshot.count
	assert unsafe { *phase } == storage.Phase.idle
	assert unsafe { *count } == 1
	storage.replace()
	assert unsafe { *phase } == storage.Phase.running
	assert unsafe { *count } == 7
	assert phase == &storage.snapshot.phase
	unsafe { *phase = storage.Phase.idle }
	assert storage.snapshot.phase == storage.Phase.idle
	assert storage.snapshot.count == 7
}
')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	e.run_files(a)!
}
