import os

const autofree_discard_single_return_source = r"struct Res {
	name string
}

@[unsafe]
fn (mut r Res) free() {
	println('single freed')
}

fn make() Res {
	return Res{name: 'x'.repeat(1000)}
}

fn main() {
	{
		_ := make()
	}
	println('after')
}
"

const autofree_discard_multi_return_source = r"struct Resource {
	id int
}

@[unsafe]
fn (mut r Resource) free() {
	println('multi freed ${r.id}')
}

fn pair() (Resource, int) {
	return Resource{id: 7}, 1
}

fn main() {
	{
		_, n := pair()
		println(n)
	}
	println('after')
}
"

const autofree_discard_multi_decl_source = r"struct Resource {
	id int
}

@[unsafe]
fn (mut r Resource) free() {
	println('freed ${r.id}')
}

fn make(id int) Resource {
	return Resource{id: id}
}

fn number(n int) int {
	println('number ${n}')
	return n
}

fn main() {
	{
		a, _ := number(1), make(2)
		_, b := make(3), number(4)
		println(a + b)
	}
	println('after')
}
"

// run_autofree_discard_program compiles and runs `source_text` under both
// autofree modes, expecting the destructor of the discarded value to run once.
fn run_autofree_discard_program(name string, source_text string, expected string) ! {
	root := os.join_path(os.vtmp_dir(), 'autofree_discard_${name}_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, source_text)!
	for flags in [['-autofree', '-gc', 'none'], ['-ownership', '-autofree', '-gc', 'none']] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', ...flags,
			'run', source])
		assert out.exit_code == 0, '${flags}: ${out.output}'
		output := out.output.replace('\r\n', '\n')
		assert output == expected, '${flags}: ${output}'
	}
}

fn test_autofree_discarded_single_return_is_released() {
	run_autofree_discard_program('single', autofree_discard_single_return_source, 'single freed\nafter\n')!
}

fn test_autofree_discarded_multi_return_slot_is_released() {
	run_autofree_discard_program('multi', autofree_discard_multi_return_source, 'multi freed 7\n1\nafter\n')!
}

fn test_autofree_discarded_multi_decl_value_is_released() {
	run_autofree_discard_program('multi_decl', autofree_discard_multi_decl_source,
		'number 1\nfreed 2\nfreed 3\nnumber 4\n5\nafter\n')!
}
