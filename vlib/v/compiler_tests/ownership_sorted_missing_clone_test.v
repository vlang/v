import os

const sorted_concrete_rejection_source = r"struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn (r Resource) < (other Resource) bool {
	return r.id < other.id
}

fn main() {
	arr := [Resource{id: 2}, Resource{id: 1}]
	out := arr.sorted()
	println(out.len)
}
"

const sorted_with_compare_concrete_rejection_source = r"struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn main() {
	arr := [Resource{id: 2}, Resource{id: 1}]
	out := arr.sorted_with_compare(|a, b| a.id - b.id)
	println(out.len)
}
"

const sorted_generic_rejection_source = r"struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn (r Resource) < (other Resource) bool {
	return r.id < other.id
}

fn sorted_generic[T](arr []T) []T {
	return arr.sorted()
}

fn main() {
	arr := [Resource{id: 2}, Resource{id: 1}]
	out := sorted_generic[Resource](arr)
	println(out.len)
}
"

const sorted_with_compare_generic_rejection_source = r"struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn sorted_generic[T](arr []T) []T {
	return arr.sorted_with_compare(|a, b| a.id - b.id)
}

fn main() {
	arr := [Resource{id: 2}, Resource{id: 1}]
	out := sorted_generic[Resource](arr)
	println(out.len)
}
"

const sorted_cloneable_source = r"struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn (mut r Resource) clone() Resource {
	return Resource{id: r.id}
}

fn (r Resource) < (other Resource) bool {
	return r.id < other.id
}

fn sorted_generic[T](arr []T) []T {
	return arr.sorted()
}

fn sorted_with_compare_generic[T](arr []T) []T {
	return arr.sorted_with_compare(|a, b| a.id - b.id)
}

fn main() {
	a := [Resource{id: 2}, Resource{id: 1}]
	out1 := a.sorted()
	assert a[0].id == 2 && a[1].id == 1
	assert out1[0].id == 1 && out1[1].id == 2
	b := [Resource{id: 4}, Resource{id: 3}]
	out2 := sorted_generic[Resource](b)
	assert out2[0].id == 3 && out2[1].id == 4
	c := [Resource{id: 6}, Resource{id: 5}]
	out3 := c.sorted_with_compare(|a, b| a.id - b.id)
	assert c[0].id == 6 && c[1].id == 5
	assert out3[0].id == 5 && out3[1].id == 6
	d := [Resource{id: 8}, Resource{id: 7}]
	out4 := sorted_with_compare_generic[Resource](d)
	assert out4[0].id == 7 && out4[1].id == 8
	println('ok')
}
"

// sorted/sorted_with_compare copy elements, so they need clone() when the element
// type requires ownership destruction, both in concrete calls and generic
// specializations (#35551).
fn test_ownership_sorted_reports_missing_clone() {
	root := os.join_path(os.vtmp_dir(), 'ownership_sorted_clone_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	fixtures := {
		'sorted_concrete':              [
			sorted_concrete_rejection_source,
			'cannot clone sorted array elements: `Resource` requires ownership destruction but has no `clone()` method',
		]
		'sorted_with_compare_concrete': [
			sorted_with_compare_concrete_rejection_source,
			'cannot clone sorted_with_compare array elements: `Resource` requires ownership destruction but has no `clone()` method',
		]
		'sorted_generic':               [
			sorted_generic_rejection_source,
			'cannot clone sorted array elements: `Resource` requires ownership destruction but has no `clone()` method',
		]
		'sorted_with_compare_generic':  [
			sorted_with_compare_generic_rejection_source,
			'cannot clone sorted_with_compare array elements: `Resource` requires ownership destruction but has no `clone()` method',
		]
	}
	for fixture, fixture_data in fixtures {
		source, expected := fixture_data[0], fixture_data[1]
		path := os.join_path(root, '${fixture}.v')
		out_path := os.join_path(root, fixture)
		os.write_file(path, source)!
		for mode in [['-no-parallel'], []string{}] {
			for flags in [['-ownership'], ['-ownership', '-autofree']] {
				out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache',
					'-gc', 'none', ...flags, ...mode, '-o', out_path, path])
				assert out.exit_code != 0, '${fixture} ${flags} ${mode}: expected compilation to fail'
				assert out.output.contains(expected), '${fixture} ${flags} ${mode}: ${out.output}'
			}
		}
	}
}

// A cloneable element keeps sorted/sorted_with_compare independent of the source.
fn test_ownership_sorted_with_clone_returns_independent_array() {
	root := os.join_path(os.vtmp_dir(), 'ownership_sorted_cloneable_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	os.write_file(path, sorted_cloneable_source)!
	for mode in [['-no-parallel'], []string{}] {
		for flags in [['-ownership'], ['-ownership', '-autofree']] {
			out_path := os.join_path(root, 'main_${flags.join('_')}_${mode.len}')
			compiled := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache',
				'-gc', 'none', ...flags, ...mode, '-o', out_path, path])
			assert compiled.exit_code == 0, '${flags} ${mode}: ${compiled.output}'
			run := os.exec([out_path])
			assert run.exit_code == 0, '${flags} ${mode}: ${run.output}'
			assert run.output.trim_space() == 'ok', '${flags} ${mode}: ${run.output}'
		}
	}
}
