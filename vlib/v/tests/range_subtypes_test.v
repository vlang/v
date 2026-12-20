import os

fn test_experimental_range_subtypes() ! {
	dir := os.join_path(os.vtmp_dir(), 'range_subtypes_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'ranges.v')
	source := 'type Percent = int in 0..100
fn identity(n int) int { return n }
fn main() {
 mut p := Percent(identity(0))
 p = identity(100)
 assert int(p) == Percent.max
 assert Percent.min == 0
}'
	os.write_file(path, source)!
	disabled := os.exec([@VEXE, '-check', path])
	assert disabled.exit_code != 0 && disabled.output.contains('require -d experimental_ranges'), disabled.output
	command := [@VEXE, '-d', 'experimental_ranges', 'run', path]
	good := os.exec(command)
	assert good.exit_code == 0, good.output
	for bad in [source.replace('identity(0)', 'identity(-1)'),
		source.replace('identity(100)', 'identity(101)')] {
		os.write_file(path, bad)!
		result := os.exec(command)
		assert result.exit_code != 0 && result.output.contains('outside integer range 0..100'), result.output
	}
	os.write_file(path, source.replace('identity(0)', '101'))!
	literal := os.exec(command)
	assert literal.exit_code != 0 && literal.output.contains('outside Percent range'), literal.output
	os.write_file(path, source.replace('0..100', '100..0'))!
	empty := os.exec(command)
	assert empty.exit_code != 0 && empty.output.contains('empty integer range'), empty.output
}

fn test_range_function_contexts() ! {
	dir := os.join_path(os.vtmp_dir(), 'range_functions_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'functions.v')
	command := [@VEXE, '-d', 'experimental_ranges', 'run', path]
	source := 'type Percent = int in 0..100
struct Sample {}
fn take(p Percent) int { return int(p) }
fn (s Sample) take(n int) int { return n }
fn outer() Percent {
	f := fn () int { return 200 }
	assert f() == 200
	return Percent(42)
}
fn main() {
	mut x := 42
	read := fn (x Percent) int { return int(x) }
	x = 200
	assert x == 200
	assert read(Percent(11)) == 11
	assert int(outer()) == 42
	assert Sample{}.take(200) == 200
	assert take(100) == 100
	g := fn () Percent { return 99 }
	assert int(g()) == 99
}'
	os.write_file(path, source)!
	valid := os.exec(command)
	assert valid.exit_code == 0, valid.output
	for bad in [source.replace('take(100)', 'take(101)'), source.replace('return 99', 'return 102')] {
		os.write_file(path, bad)!
		rejected := os.exec(command)
		assert rejected.exit_code != 0 && rejected.output.contains('outside Percent range'), rejected.output
	}
}
