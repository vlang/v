module eval

import v.parser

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
