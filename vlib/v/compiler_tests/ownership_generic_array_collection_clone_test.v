import os

const generic_array_clone_rejection_source = r"struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn clone_generic[T](arr &[]T) []T {
	return arr.clone()
}

fn main() {
	arr := [Resource{id: 1}]
	out := clone_generic[Resource](&arr)
	println(out.len)
}
"

const generic_array_reverse_rejection_source = r"struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn reverse_generic[T](arr &[]T) []T {
	return arr.reverse()
}

fn main() {
	arr := [Resource{id: 1}]
	out := reverse_generic[Resource](&arr)
	println(out.len)
}
"

const generic_array_repeat_rejection_source = r"struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn repeat_generic[T](arr []T) []T {
	return arr.repeat(2)
}

fn main() {
	arr := [Resource{id: 1}]
	out := repeat_generic[Resource](arr)
	println(out.len)
}
"

const generic_array_filter_rejection_source = r"struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn filter_generic[T](arr []T) []T {
	return arr.filter(true)
}

fn main() {
	arr := [Resource{id: 1}]
	out := filter_generic[Resource](arr)
	println(out.len)
}
"

const generic_array_map_rejection_source = r"struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn map_generic[T](arr []T) []T {
	return arr.map(it)
}

fn main() {
	arr := [Resource{id: 1}]
	out := map_generic[Resource](arr)
	println(out.len)
}
"

const generic_array_spread_rejection_source = r"struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn spread_generic[T](arr []T) []T {
	return [...arr]
}

fn main() {
	arr := [Resource{id: 1}]
	out := spread_generic[Resource](arr)
	println(out.len)
}
"

const generic_array_cloneable_source = r"struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn (mut r Resource) clone() Resource {
	return Resource{id: r.id}
}

fn clone_generic[T](arr &[]T) []T {
	return arr.clone()
}

fn reverse_generic[T](arr &[]T) []T {
	return arr.reverse()
}

fn repeat_generic[T](arr []T) []T {
	return arr.repeat(2)
}

fn filter_generic[T](arr []T) []T {
	return arr.filter(true)
}

fn map_generic[T](arr []T) []T {
	return arr.map(it)
}

fn spread_generic[T](arr []T) []T {
	return [...arr]
}

fn main() {
	a := [Resource{id: 1}]
	b := [Resource{id: 1}]
	c := [Resource{id: 1}]
	d := [Resource{id: 1}]
	e := [Resource{id: 1}]
	f := [Resource{id: 1}]
	println(clone_generic[Resource](&a).len)
	println(reverse_generic[Resource](&b).len)
	println(repeat_generic[Resource](c).len)
	println(filter_generic[Resource](d).len)
	println(map_generic[Resource](e).len)
	println(spread_generic[Resource](f).len)
}
"

// A generic specialization must report the same missing-clone diagnostics as a
// concrete array method call instead of lowering to an alias or empty placeholder
// (#35345).
fn test_ownership_generic_array_collection_methods_report_missing_clone() {
	root := os.join_path(os.vtmp_dir(), 'ownership_generic_array_clone_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	fixtures := {
		'clone':   [
			generic_array_clone_rejection_source,
			'cannot clone array elements: `Resource` requires ownership destruction but has no `clone()` method',
		]
		'reverse': [
			generic_array_reverse_rejection_source,
			'cannot reverse array elements: `Resource` requires ownership destruction but has no `clone()` method',
		]
		'repeat':  [
			generic_array_repeat_rejection_source,
			'cannot repeat array elements: `Resource` requires ownership destruction but has no `clone()` method',
		]
		'filter':  [
			generic_array_filter_rejection_source,
			'cannot filter array elements: `Resource` requires ownership destruction but has no `clone()` method',
		]
		'map':     [
			generic_array_map_rejection_source,
			'cannot clone borrowed array.map result: `Resource` requires ownership destruction but has no `clone()` method',
		]
		'spread':  [
			generic_array_spread_rejection_source,
			'cannot clone array spread elements: `Resource` requires ownership destruction but has no `clone()` method',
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

// Cloneable array elements must keep compiling through generic collection
// specializations; repeat also needs its owned helper marked used (#35345, #35347).
fn test_ownership_generic_array_collection_methods_with_clone_work() {
	root := os.join_path(os.vtmp_dir(), 'ownership_generic_array_cloneable_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	os.write_file(path, generic_array_cloneable_source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-gc',
			'none', '-ownership', ...mode, 'run', path])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.trim_space() == '1\n1\n2\n1\n1\n1', '${mode}: ${out.output}'
	}
}
