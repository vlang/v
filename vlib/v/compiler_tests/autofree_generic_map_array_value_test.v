// vtest ownership
import arrays.parallel
import os

const generic_map_array_source = "module main

struct Store[K, V] {
mut:
	values map[K][]V
}

fn (mut s Store[K, V]) add(key K, value V) {
	mut list := s.values[key]
	list << value
	s.values[key] = list
}

fn main() {
	mut ints := Store[string, int]{}
	ints.add('a', 1)
	ints.add('a', 2)
	assert ints.values['a'] == [1, 2]

	mut strings := Store[string, string]{}
	strings.add('a', 'one')
	strings.add('a', 'two')
	assert strings.values['a'] == ['one', 'two']

	mut many := Store[int, int]{}
	many.add(7, 10)
	many.add(7, 20)
	many.add(7, 30)
	assert many.values[7] == [10, 20, 30]
	println('ok')
}
"

fn test_autofree_generic_map_array_value_stays_independent() ! {
	root := os.join_path(os.vtmp_dir(), 'autofree_generic_map_array_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, generic_map_array_source)!
	mut commands := [][]string{}
	for flags in [['-autofree'], ['-ownership', '-autofree']] {
		for mode in [['-no-parallel'], []string{}] {
			output := os.join_path(root, 'program_${commands.len}')
			commands << [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-gc',
				'none', ...flags, ...mode, '-o', output, 'run', source]
		}
	}
	results := parallel.amap(commands, fn (args []string) os.Result {
		return os.exec(args)
	}, workers: 4)
	for i, out in results {
		assert out.exit_code == 0, '${commands[i]}: ${out.output}'
		assert out.output.trim_space() == 'ok', '${commands[i]}: ${out.output}'
	}
}
