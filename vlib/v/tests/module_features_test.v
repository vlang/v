import os

fn test_declarations_across_module_files() ! {
	dir := os.join_path(os.vtmp_dir(), 'module_features_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	types := 'module main
type Percent = int in 0..100
type UserId = distinct u64
enum Color { red green }
struct Span {
mut:
 lo int
 hi int
} invariant lo <= hi
'
	caller := 'module main
fn main() {
 mut s := Span{lo:1,hi:4}
 s.set(2)
 mut counts := [Color]int{}
 counts[Color.green] = move(y:50,x:UserId(1))
 assert s.lo == 2 && counts[.green] == 51
 assert Percent.max == 100
}
'
	os.write_file(os.join_path(dir, 'methods.v'), 'module main
fn (mut s Span) set(n int) { s.lo = n }
')!
	os.write_file(os.join_path(dir, 'functions.v'), 'module main
fn move(x UserId, y Percent) int { return int(x)+int(y) }
fn identity(n int) int { return n }
')!
	file := os.join_path(dir, 'caller.v')
	os.write_file(file, caller)!
	os.write_file(os.join_path(dir, 'types.v'), types)!
	for args in [[@VEXE, 'run', dir], [@VEXE, '-no-parallel', 'run', dir]] {
		run := os.exec(args)
		assert run.exit_code == 0, run.output
	}
	for source, expected in {
		caller.replace('y:50', 'y:101'):           'outside Percent range'
		caller.replace('lo:1', 'lo:5'):            'literal violates invariant'
		caller.replace('s.set(2)', 's.set(5)'):    'type invariant failed'
		caller.replace('y:50', 'y:identity(101)'): 'outside integer range'
	} {
		os.write_file(file, source)!
		run := os.exec([@VEXE, 'run', dir])
		assert run.exit_code != 0 && run.output.contains(expected), run.output
	}
}

fn test_global_frame_across_files() ! {
	dir := os.join_path(os.vtmp_dir(), 'global_frame_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'state.v'), '@[has_globals]
module main
__global (
 total int
 other int
)')!
	file := os.join_path(dir, 'main.v')
	source := 'module main
fn step() modifies total { total++ }
fn main() { step() assert total == 1 }
'
	os.write_file(file, source)!
	ok := os.exec([@VEXE, 'run', dir])
	assert ok.exit_code == 0, ok.output
	os.write_file(file, source.replace('total++', 'other++'))!
	bad := os.exec([@VEXE, '-check', dir])
	assert bad.exit_code != 0 && bad.output.contains('outside modifies clause'), bad.output
}

fn test_range_in_imported_module_survives_parser_workers() ! {
	dir := os.join_path(os.vtmp_dir(), 'import_ranges_${os.getpid()}')
	lib := os.join_path(dir, 'sample')
	os.mkdir_all(lib)!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'main.v'), 'module main
import sample
fn main() { assert sample.answer(99) == 100 }
')!
	os.write_file(os.join_path(lib, 'a.v'), 'module sample
type Percent = int in 0..100
')!
	os.write_file(os.join_path(lib, 'b.v'), 'module sample
fn value(p Percent) int { return int(p) }
')!
	os.write_file(os.join_path(lib, 'c.v'), 'module sample
fn next(n int) int { return n + 1 }
')!
	os.write_file(os.join_path(lib, 'd.v'), 'module sample
pub fn answer(n int) int { return value(next(n)) }
')!
	valid := os.exec([@VEXE, 'run', dir])
	assert valid.exit_code == 0, valid.output
	os.write_file(os.join_path(dir, 'main.v'), 'module main
import sample
fn main() { println(sample.answer(100)) }
')!
	bad := os.exec([@VEXE, 'run', dir])
	assert bad.exit_code != 0 && bad.output.contains('outside integer range'), bad.output
}

fn test_imported_types_and_named_calls() ! {
	dir := os.join_path(os.vtmp_dir(), 'qualified_features_${os.getpid()}')
	lib := os.join_path(dir, 'units')
	os.mkdir_all(lib)!
	defer { os.rmdir_all(dir) or {} }
	api := 'module units
pub type Percent = int in 0..100
pub enum Color { red green }
pub struct Span {
pub:
 lo int
 hi int
} static_predicate lo <= hi
pub fn move(x int, y Percent) int { return x + int(y) }
'
	main := 'module main
import units as u
struct Gauge { level u.Percent }
fn main() {
 g := Gauge{level: 10}
 assert int(g.level) == 10
 a := u.Span{lo:1,hi:3}
 p := u.Percent(50)
 assert u.move(y:p,x:a.hi) == 53
 assert u.Percent.max == 100
 mut counts := [u.Color]int{}
 counts[u.Color.green] = 4
 assert counts[.green] == 4
}
'
	path := os.join_path(dir, 'main.v')
	decl := os.join_path(lib, 'types.v')
	os.write_file(decl, api)!
	os.write_file(path, main)!
	ok := os.exec([@VEXE, 'run', dir])
	assert ok.exit_code == 0, ok.output
	for source, message in {
		main.replace('level: 10', 'level: 101'):     'outside u.Percent range'
		main.replace('y:p', 'y:101'):                'outside u.Percent range'
		main.replace('Percent(50)', 'Percent(101)'): 'outside u.Percent range'
		main.replace('y:p', 'y:int(101)'):           'outside integer range'
		main.replace('lo:1', 'lo:6'):                'literal violates invariant'
	} {
		os.write_file(path, source)!
		bad := os.exec([@VEXE, 'run', dir])
		assert bad.exit_code != 0 && bad.output.contains(message), bad.output
	}
	os.write_file(decl, api.replace('static_predicate', 'dynamic_predicate'))!
	os.write_file(path, main.replace('lo:1', 'lo:6'))!
	dynamic := os.exec([@VEXE, 'run', dir])
	assert dynamic.exit_code != 0 && dynamic.output.contains('type invariant failed'), dynamic.output
}

fn test_range_field_and_indirect_checks() ! {
	dir := os.join_path(os.vtmp_dir(), 'range_storage_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	source := 'type Percent = int in 0..100
struct Gauge {
mut:
 level Percent
}
fn take(p Percent) int { return int(p) }
fn main(){
 mut g := Gauge{level:50}
 g.level = 51
 f := take
 assert f(100) == 100
 assert int(g.level) == 51
}'
	os.write_file(path, source)!
	valid := os.exec([@VEXE, 'run', path])
	assert valid.exit_code == 0, valid.output
	for bad, reason in {
		source.replace('level:50', 'level:101'):     'outside Percent range'
		source.replace('level = 51', 'level = 101'): 'outside Percent range'
		source.replace('f(100)', 'f(101)'):          'outside integer range'
	} {
		os.write_file(path, bad)!
		result := os.exec([@VEXE, 'run', path])
		assert result.exit_code != 0 && result.output.contains(reason), result.output
	}
}

fn test_range_record_initialization() ! {
	dir := os.join_path(os.vtmp_dir(), 'range_record_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	source := 'type Slot = int in 1..8
struct Row {
 label int
 slot Slot
}
fn main() {
 a := Row{9, 2}
 b := Row{...a, label: 10}
 assert int(b.slot) == 2
}'
	for valid in [source, source.replace('slot Slot', 'slot Slot = 2').replace('9, 2', '')] {
		os.write_file(path, valid)!
		ok := os.exec([@VEXE, 'run', path])
		assert ok.exit_code == 0, ok.output
	}
	for bad in [source.replace('9, 2', 'label: 9'), source.replace('9, 2', '9, 11'),
		source.replace('label: 10', 'slot: 11'), source.replace('slot Slot', 'slot Slot = 11')] {
		os.write_file(path, bad)!
		result := os.exec([@VEXE, '-check', path])
		assert result.exit_code != 0 && result.output.contains('outside Slot range'), result.output
	}
}
