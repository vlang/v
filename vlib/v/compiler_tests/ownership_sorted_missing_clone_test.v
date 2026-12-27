import os

// Only sorted() needs a comparison operator. Keep the comparator case independent.
const sorted_rejection_types = r"struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn (r Resource) < (other Resource) bool {
	return r.id < other.id
}

struct ComparedResource implements Drop {
	id int
}

fn (mut r ComparedResource) drop() {}
"

const sorted_concrete_rejection_source = sorted_rejection_types + r"
fn main() {
	arr := [Resource{id: 2}, Resource{id: 1}]
	out := arr.sorted()
	println(out.len)
	items := [ComparedResource{id: 2}, ComparedResource{id: 1}]
	ordered := items.sorted_with_compare(|a, b| a.id - b.id)
	println(ordered.len)
}
"

const sorted_generic_rejection_source = sorted_rejection_types + r"
fn sorted_generic[T](arr []T) []T {
	return arr.sorted()
}

fn sorted_with_compare_generic[T](arr []T) []T {
	return arr.sorted_with_compare(|a, b| a.id - b.id)
}

fn main() {
	arr := [Resource{id: 2}, Resource{id: 1}]
	out := sorted_generic[Resource](arr)
	println(out.len)
	items := [ComparedResource{id: 2}, ComparedResource{id: 1}]
	ordered := sorted_with_compare_generic[ComparedResource](items)
	println(ordered.len)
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

fn check_sorted_fixture(name string, source string, expected_errors []string) ! {
	root := os.join_path(os.vtmp_dir(), 'ownership_sorted_${name}_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	os.write_file(path, source)!
	variants := [['-ownership'], ['-ownership', '-autofree']]
	for mode in [['-no-parallel'], []string{}] {
		mut builds := []thread os.Result{}
		mut binaries := []string{}
		for flags in variants {
			out_path := os.join_path(root, 'main_${flags.join('_')}_${mode.len}')
			binaries << out_path
			builds << spawn os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache',
				'-gc', 'none', ...flags, ...mode, '-o', out_path, path])
		}
		for i, compiled in builds.wait() {
			context := '${name} ${variants[i]} ${mode}'
			if expected_errors.len > 0 {
				assert compiled.exit_code != 0, '${context}: expected compilation to fail'
				for expected in expected_errors {
					assert compiled.output.contains(expected), '${context}: missing ${expected} in ${compiled.output}'
				}
				continue
			}
			assert compiled.exit_code == 0, '${context}: ${compiled.output}'
			run := os.exec([binaries[i]])
			assert run.exit_code == 0, '${context}: ${run.output}'
			assert run.output.trim_space() == 'ok', '${context}: ${run.output}'
		}
	}
}

// sorted/sorted_with_compare copy elements, so they need clone() when the element
// type requires ownership destruction, both in concrete calls and generic
// specializations (#35551).
fn test_ownership_sorted_reports_missing_clone() {
	expected := [
		'cannot clone sorted array elements: `Resource` requires ownership destruction but has no `clone()` method',
		'cannot clone sorted_with_compare array elements: `ComparedResource` requires ownership destruction but has no `clone()` method',
	]
	// Concrete errors stop compilation before generic specialization.
	check_sorted_fixture('concrete', sorted_concrete_rejection_source, expected)!
	check_sorted_fixture('generic', sorted_generic_rejection_source, expected)!
}

// A cloneable element keeps sorted/sorted_with_compare independent of the source.
fn test_ownership_sorted_with_clone_returns_independent_array() {
	check_sorted_fixture('cloneable', sorted_cloneable_source, [])!
}
