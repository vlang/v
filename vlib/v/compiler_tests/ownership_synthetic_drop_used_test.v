import os

const map_literal_move_source = r"struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn take(m map[string]Resource) int {
	return m.len
}

fn main() {
	m := {'a': Resource{id: 1}}
	println(take(m))
}
"

const generic_map_spread_cloneable_source = r"struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn (mut r Resource) clone() Resource {
	println('clone ${r.id}')
	return Resource{id: r.id}
}

fn spread_generic[T](m map[string]T) map[string]T {
	return map[string]T{...m}
}

fn main() {
	m := {'a': Resource{id: 7}}
	out := spread_generic[Resource](m)
	println(out.len)
}
"

// The only generic calls of the programs below are in drop(), which only synthetic drops reach.
const generic_drop_prelude = r"struct Resource implements Drop {
	id int
}

fn label[T](x T) string {
	return 'drop ${x}'
}

fn (mut r Resource) drop() {
	println(label[int](r.id))
}

fn take(m map[string]Resource) int {
	return m.len
}

fn take_array(a []Resource) int {
	return a.len
}
"

const map_literal_overwrite_main = r"
fn main() {
	k := ['a', 'b'][0]
	m := {
		'a': Resource{id: 1}
		k:   Resource{id: 2}
	}
	println(take(m))
}
"

const container_overwrite_main = r"
fn empty_map() map[string]Resource {
	return {}
}

fn main() {
	mut m := empty_map()
	m['a'] = Resource{id: 1}
	m['a'] = Resource{id: 2}
	m.delete('a')
	println(take(m))
	mut a := []Resource{len: 2, init: Resource{index + 10}}
	a[0] = Resource{id: 3}
	a.delete(1)
	a.clear()
	println(take_array(a))
}
"

const generic_map_main = r"
fn (r Resource) clone() Resource {
	return Resource{id: r.id}
}

fn spread_generic[T](m map[string]T, k string, v T) map[string]T {
	return map[string]T{
		...m
		k: v
	}
}

fn main() {
	mut m := map[string]Resource{}
	m['a'] = Resource{id: 1}
	println(take(spread_generic(m, 'a', Resource{id: 2})))
}
"

fn test_ownership_synthetic_drop_keeps_drop_method_used() {
	root := os.join_path(os.vtmp_dir(), 'ownership_synthetic_drop_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	fixtures := {
		'map_literal_move':   [map_literal_move_source, '1']
		'generic_map_spread': [generic_map_spread_cloneable_source, 'clone 7\n1']
	}
	for name, fixture in fixtures {
		source, expected := fixture[0], fixture[1]
		path := os.join_path(root, '${name}.v')
		os.write_file(path, source)!
		for mode in [['-no-parallel'], []string{}] {
			tag := if mode.len == 0 { 'parallel' } else { 'serial' }
			out_path := os.join_path(root, '${name}_${tag}')
			for flags in [['-ownership'], ['-ownership', '-autofree']] {
				out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache',
					'-gc', 'none', ...flags, ...mode, '-o', out_path, path])
				assert out.exit_code == 0, '${name} ${flags} ${mode}: ${out.output}'
				run := os.exec([out_path])
				assert run.exit_code == 0, '${name} ${flags} ${mode}: ${run.output}'
				assert run.output.trim_space() == expected.trim_space(), '${name} ${flags} ${mode}: ${run.output}'
			}
		}
	}
}

fn test_ownership_synthetic_drop_keeps_generic_callees_of_drop() {
	root := os.join_path(os.vtmp_dir(), 'ownership_synthetic_generic_drop_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	fixtures := {
		'map_literal_overwrite': [map_literal_overwrite_main, 'drop 1\n1']
		'container_overwrite':   [container_overwrite_main, 'drop 1\ndrop 2\n0\ndrop 10\ndrop 11\ndrop 3\n0']
		'generic_map':           [generic_map_main, 'drop 1\ndrop 1\n1']
	}
	for name, fixture in fixtures {
		path := os.join_path(root, '${name}.v')
		os.write_file(path, generic_drop_prelude + fixture[0])!
		for mode in [['-no-parallel'], []string{}] {
			tag := if mode.len == 0 { 'parallel' } else { 'serial' }
			out_path := os.join_path(root, '${name}_${tag}')
			out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-gc',
				'none', '-ownership', ...mode, '-o', out_path, path])
			assert out.exit_code == 0, '${name} ${mode}: ${out.output}'
			run := os.exec([out_path])
			assert run.exit_code == 0, '${name} ${mode}: ${run.output}'
			assert run.output.trim_space() == fixture[1], '${name} ${mode}: ${run.output}'
		}
	}
}
