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
