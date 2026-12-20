// vtest ownership
import os

const generic_map_index_move_source = "fn run[T](x T) {
	mut m := map[string][]int{}
	mut a := m['k'] or { []int{} }
	a << 1
	m['k'] = a
	mut b := m['k'] or { []int{} }
	b << 2
	m['k'] = b
	println(m)
	_ = x
}

fn main() {
	run(1)
}
"

// A map index read inside a generic function moves the slice element out of the
// map. Replacing the entry must not free storage the new value still uses; every
// mode must see the replaced slices intact.
fn test_generic_map_index_read_move_replacement() {
	root := os.join_path(os.vtmp_dir(), 'generic_map_index_move_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, generic_map_index_move_source)!
	for flags in [[]string{}, ['-ownership'], ['-autofree'], ['-ownership', '-autofree']] {
		for mode in [['-no-parallel'], []string{}] {
			out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-gc',
				'none', ...flags, ...mode, 'run', source])
			assert out.exit_code == 0, '${flags} ${mode}: ${out.output}'
			assert out.output.trim_space() == "{'k': [1, 2]}", '${flags} ${mode}: ${out.output}'
		}
	}
}
