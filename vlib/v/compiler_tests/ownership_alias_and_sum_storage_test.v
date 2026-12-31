// vtest ownership
import os

const storage_source = r"
type Vec3 = [3]f64
type MaybeName = ?string
type Callback = fn (int) int
type CallbackPtr = &Callback

fn find() MaybeName {
	return 'x'
}

fn check_alias() {
	v := Vec3([1.0, 2, 3]!)
	assert v[1] == 2.0
	name := find() or { 'none' }
	assert name == 'x'
	println('ok')
}

struct Text {
	s string
}

struct Number {
	n int
}

type Value = Number | Text

fn parse() Text {
	return Text{'a'}
}

fn pair() (Text, int) {
	return Text{'b'}, 2
}

fn single() {
	mut v := Value(Number{1})
	v = parse()
	assert (v as Text).s == 'a'
}

fn multiple() {
	mut v := Value(Number{1})
	mut n := 0
	if v is Number {
		v, n = pair()
	}
	assert n == 2
	assert (v as Text).s == 'b'
}

fn same_name() {
	v := parse()
	assert v.s == 'a'
}

fn check_sum() {
	single()
	multiple()
	same_name()
	println('ok')
}

fn main() {
	match arguments()[1] {
		'alias' { check_alias() }
		'sum' { check_sum() }
		else { panic('unknown storage case') }
	}
}
"

const storage_root = os.join_path(os.vtmp_dir(), 'alias_sum_storage_${os.getpid()}')
const storage_path = os.join_path(storage_root, 'main.v')

fn testsuite_begin() {
	os.mkdir(storage_root) or { panic(err) }
	os.write_file(storage_path, storage_source) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(storage_root) or {}
}

fn check_storage_program(name string, mode string) {
	// Build once per mode and run each case in a separate process.
	bin := os.join_path(storage_root, mode.trim_left('-') + $if windows { '.exe' } $else { '' })
	out := if os.is_file(bin) {
		os.exec([bin, name])
	} else {
		os.exec([@VEXE, mode, '-gc', 'none', '-o', bin, 'run', storage_path, name])
	}
	assert out.exit_code == 0, '${name} ${mode}: ${out.output}'
	assert out.output.trim_space() == 'ok', out.output
}

fn test_autofree_alias_storage() {
	check_storage_program('alias', '-autofree')
}

fn test_sum_assignment_storage() {
	for mode in ['-autofree', '-ownership'] {
		check_storage_program('sum', mode)
	}
}
