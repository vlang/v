import os

fn test_distinct_numeric_conversions() ! {
	dir := os.join_path(os.vtmp_dir(), 'distinct_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'units.v')
	source := 'type UserId = distinct u64
type OrderId = distinct u64
type Meters = distinct f64
type Seconds = distinct f64
fn take(id UserId) u64 { return u64(id) }
fn main() {
 mut a := UserId(2)
 b := OrderId(3)
 a = UserId(b)
 assert take(a) == 3
 assert Meters(1.0) + Meters(2.0) == Meters(3.0)
}
'
	os.write_file(path, source)!
	ok := os.exec([@VEXE, '-d', 'experimental_distinct', 'run', path])
	assert ok.exit_code == 0, ok.output
	for bad in ['take(b)', 'take(u64(1))', 'take(1)', 'a = b', 'a = u64(1)',
		'println(Meters(2.0) + Seconds(1.0))', 'println(a == b)', 'println(a + b)'] {
		os.write_file(path, source.replace('assert take(a)', bad + '\n assert take(a)'))!
		rejected := os.exec([@VEXE, '-d', 'experimental_distinct', '-check', path])
		assert rejected.exit_code != 0, bad
	}
}
