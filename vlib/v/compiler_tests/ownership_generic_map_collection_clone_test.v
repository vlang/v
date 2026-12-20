import os

const generic_map_clone_rejection_source = r"struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn clone_generic_map[T](m &map[string]T) map[string]T {
	return m.clone()
}

fn main() {
	m := {'a': Resource{id: 7}}
	out := clone_generic_map[Resource](&m)
	println(out.len)
}
"

const generic_map_values_rejection_source = r"struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn values_generic_map[T](m &map[string]T) []T {
	return m.values()
}

fn main() {
	m := {'a': Resource{id: 7}}
	out := values_generic_map[Resource](&m)
	println(out.len)
}
"

const generic_map_spread_rejection_source = r"struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn spread_generic_map[T](m map[string]T) map[string]T {
	return map[string]T{...m}
}

fn main() {
	m := {'a': Resource{id: 7}}
	out := spread_generic_map[Resource](m)
	println(out.len)
}
"

const generic_map_inferred_spread_rejection_source = r"struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn spread_generic_map[T](m map[string]T) map[string]T {
	return {...m}
}

fn main() {
	m := {'a': Resource{id: 7}}
	out := spread_generic_map[Resource](m)
	println(out.len)
}
"

const generic_map_cloneable_source = r"struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn (mut r Resource) clone() Resource {
	println('clone ${r.id}')
	return Resource{id: r.id}
}

fn clone_generic_map[T](m &map[string]T) map[string]T {
	return m.clone()
}

fn values_generic_map[T](m &map[string]T) []T {
	return m.values()
}

fn main() {
	m := {'a': Resource{id: 7}}
	cloned := clone_generic_map[Resource](&m)
	println(cloned.len)
	println(cloned['a'].id)
	values := values_generic_map[Resource](&m)
	println(values.len)
	println(values[0].id)
}
"

// A generic specialization must report the same missing-clone diagnostics as a
// concrete map method call or spread instead of lowering to a shallow copy or a
// zero placeholder (#35346).
fn test_ownership_generic_map_collection_methods_report_missing_clone() {
	root := os.join_path(os.vtmp_dir(), 'ownership_generic_map_clone_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	fixtures := {
		'clone':           [
			generic_map_clone_rejection_source,
			'cannot clone map values: `Resource` requires ownership destruction but has no `clone()` method',
		]
		'values':          [
			generic_map_values_rejection_source,
			'cannot return independent map values: `Resource` requires ownership destruction but has no `clone()` method',
		]
		'spread':          [
			generic_map_spread_rejection_source,
			'cannot clone map spread values: `Resource` requires ownership destruction but has no `clone()` method',
		]
		'inferred_spread': [
			generic_map_inferred_spread_rejection_source,
			'cannot clone map spread values: `Resource` requires ownership destruction but has no `clone()` method',
		]
	}
	for fixture, fixture_data in fixtures {
		source, expected := fixture_data[0], fixture_data[1]
		path := os.join_path(root, '${fixture}.v')
		out_path := os.join_path(root, fixture)
		os.write_file(path, source)!
		for mode in [['-no-parallel'], []string{}] {
			out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-gc',
				'none', '-ownership', ...mode, '-o', out_path, path])
			assert out.exit_code != 0, '${fixture} ${mode}: expected compilation to fail'
			assert out.output.contains(expected), '${fixture} ${mode}: ${out.output}'
		}
	}
}

// Cloneable map values must keep compiling through generic specializations and
// be cloned into independent entries (#35346).
fn test_ownership_generic_map_cloneable_methods_work() {
	root := os.join_path(os.vtmp_dir(), 'ownership_generic_map_cloneable_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	os.write_file(path, generic_map_cloneable_source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-gc',
			'none', '-ownership', ...mode, 'run', path])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.trim_space() == 'clone 7\n1\n7\nclone 7\n1\n7', '${mode}: ${out.output}'
	}
}
