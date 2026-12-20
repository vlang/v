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
