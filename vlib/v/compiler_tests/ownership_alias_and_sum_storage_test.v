// vtest ownership
import os

const alias_storage_source = r"
type Vec3 = [3]f64
type MaybeName = ?string
type Callback = fn (int) int
type CallbackPtr = &Callback

fn find() MaybeName {
	return 'x'
}

fn main() {
	v := Vec3([1.0, 2, 3]!)
	assert v[1] == 2.0
	name := find() or { 'none' }
	assert name == 'x'
	println('ok')
}
"

const sum_storage_source = r"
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

fn main() {
	single()
	multiple()
	same_name()
	println('ok')
}
"

fn check_storage_program(name string, code string, mode string) ! {
	root := os.join_path(os.vtmp_dir(), 'storage_${name}_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, code)!
	out := os.exec([@VEXE, mode, '-gc', 'none', 'run', source])
	assert out.exit_code == 0, '${name} ${mode}: ${out.output}'
	assert out.output.trim_space() == 'ok', out.output
}

fn test_autofree_alias_storage() {
	check_storage_program('alias', alias_storage_source, '-autofree')!
}

fn test_sum_assignment_storage() {
	for mode in ['-autofree', '-ownership'] {
		check_storage_program('sum', sum_storage_source, mode)!
	}
}
