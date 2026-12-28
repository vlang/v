import arrays
import os

const vexe = os.getenv_opt('VEXE') or { @VEXE }

const qsort_program = "struct Item {
	key  int
	name string
}

fn descending(a &int, b &int) int {
	return if *a > *b { -1 } else if *a < *b { 1 } else { 0 }
}

fn main() {
	mut ints := [5, 3, -1, 9, 2, 0, -7, 3]
	ints.sort()
	println(ints)
	ints.sort(a > b)
	println(ints)
	ints.sort_with_compare(fn (a &int, b &int) int {
		return if *a < *b { -1 } else if *a > *b { 1 } else { 0 }
	})
	println(ints)
	ints.sort_with_compare(descending)
	println(ints)
	mut empty := []int{}
	empty.sort()
	println(empty)
	mut one := [4]
	one.sort()
	println(one)
	mut two := [2, -2]
	two.sort()
	println(two)
	mut words := ['pear', 'fig', '', 'apple', 'fig', 'banana']
	words.sort()
	println(words)
	mut bytes := [u8(200), 1, 255, 0, 7]
	bytes.sort()
	println(bytes)
	mut items := [Item{3, 'c'}, Item{-4, 'd'}, Item{1, 'a'}, Item{2, 'b'}]
	items.sort(a.key < b.key)
	println(items.map(it.name))
	mut many := []int{}
	mut value := 12345
	for _ in 0 .. 1000 {
		value = (value * 1103 + 12345) % 65537
		many << value - 32768
	}
	many.sort()
	for i in 1 .. many.len {
		if many[i - 1] > many[i] {
			println('unsorted')
			return
		}
	}
	println('many sorted')
}
"

const qsort_output = "[-7, -1, 0, 2, 3, 3, 5, 9]
[9, 5, 3, 3, 2, 0, -1, -7]
[-7, -1, 0, 2, 3, 3, 5, 9]
[9, 5, 3, 3, 2, 0, -1, -7]
[]
[4]
[-2, 2]
['', 'apple', 'banana', 'fig', 'fig', 'pear']
[0, 1, 7, 200, 255]
['d', 'a', 'b', 'c']
many sorted
"

fn qsort_c_function(source string, name string) string {
	for line in source.split_into_lines() {
		if !line.starts_with('\t') && line.ends_with(' {')
			&& (line.contains(' ${name}(') || line.contains(' (${name})(')) {
			return source.all_after(line).all_before('\n}\n')
		}
	}
	return ''
}

// The C backend emits V's `int` as 64 bits, so a comparator's -1 is only negative
// when `qsort` calls it through a type that returns a 32-bit C `int`. OpenBSD is
// missing here because the driver rejects `-freestanding` for it.
fn test_bare_qsort_is_shared_and_calls_a_c_comparator() ! {
	root := os.join_path(os.vtmp_dir(), 'bare_qsort_targets_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, qsort_program)!
	targets := ['macos', 'freebsd', 'netbsd', 'dragonfly', 'solaris']
	for batch in arrays.chunk(targets, 3) {
		outputs := batch.map(os.join_path(root, it + '.c'))
		mut jobs := []thread os.Result{}
		for i, target in batch {
			jobs << spawn os.exec([vexe, '-os', target, '-arch', 'amd64', '-freestanding', '-gc',
				'none', '-o', outputs[i], source])
		}
		for i, built in jobs.wait() {
			target := batch[i]
			assert built.exit_code == 0, '${target}: ${built.output}'
			generated := os.read_file(outputs[i])!
			assert qsort_c_function(generated, 'qsort').contains('__qsort('), target
			assert qsort_c_function(generated, '__qsort').contains('bare_qsort('), target
			sort := qsort_c_function(generated, 'bare_qsort')
			callback := sort.all_before(' compare = ').all_after_last('\n').trim_space()
			assert generated.contains('typedef i32 (*${callback})(void*, void*);'), '${target}: ${sort}'
		}
	}
}

// Run the bare runtime's own `qsort` where a bare binary can run.
fn test_bare_qsort_sorts() ! {
	$if !(macos || freebsd || netbsd || dragonfly || solaris) {
		return
	}
	$if !amd64 && !arm64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'bare_qsort_run_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, qsort_program)!
	executable := os.join_path(root, 'main')
	built := os.exec([vexe, '-freestanding', '-gc', 'none', '-b', 'c', '-cc', 'cc', '-o', executable,
		source])
	assert built.exit_code == 0, built.output
	ran := os.exec([executable])
	assert ran.exit_code == 0, ran.output
	assert ran.output == qsort_output, ran.output
}
