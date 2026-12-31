import os

const map_literal_move_source = r"struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn take(m map[string]Resource) int {
	return m.len
}

pub fn exercise() {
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

pub fn exercise() {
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
pub fn exercise() {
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

pub fn exercise() {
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

pub fn exercise() {
	mut m := map[string]Resource{}
	m['a'] = Resource{id: 1}
	println(take(spread_generic(m, 'a', Resource{id: 2})))
}
"

struct SyntheticDropCase {
	source   string
	expected string
}

// Give each case its own Resource, drop method and generic helpers so one case
// cannot keep another's destructor or its callees reachable.
fn write_synthetic_drop_cases(root string, cases map[string]SyntheticDropCase) !string {
	mut imports := []string{}
	mut branches := []string{}
	for name, fixture in cases {
		dir := os.join_path(root, name)
		os.mkdir_all(dir)!
		os.write_file(os.join_path(dir, 'case.v'), 'module ${name}\n\n' + fixture.source)!
		imports << 'import ${name}'
		branches << "\t\t'${name}' { ${name}.exercise() }"
	}
	path := os.join_path(root, 'main.v')
	os.write_file(path, "module main

${imports.join('\n')}

fn main() {
	match arguments()[1] {
${branches.join('\n')}
		else { panic('unknown synthetic drop case') }
	}
}
")!
	return path
}

fn check_synthetic_drop_builds(path string, cases map[string]SyntheticDropCase, variants [][]string) {
	base := path.all_before_last('.')
	mut builds := []thread os.Result{}
	mut binaries := []string{}
	for flags in variants {
		binary := base + flags.join('')
		binaries << binary
		builds << spawn os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache',
			'-gc', 'none', ...flags, '-o', binary, path])
	}
	for i, compiled in builds.wait() {
		assert compiled.exit_code == 0, '${variants[i]}: ${compiled.output}'
		for name, fixture in cases {
			run := os.exec([binaries[i], name])
			context := '${name} ${variants[i]}: ${run.output}'
			assert run.exit_code == 0, context
			assert run.output.trim_space() == fixture.expected, context
		}
	}
}

fn test_ownership_synthetic_drop_keeps_drop_method_used() {
	root := os.join_path(os.vtmp_dir(), 'ownership_synthetic_drop_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	cases := {
		'map_literal_move':   SyntheticDropCase{map_literal_move_source, '1'}
		'generic_map_spread': SyntheticDropCase{generic_map_spread_cloneable_source, 'clone 7\n1'}
	}
	path := write_synthetic_drop_cases(root, cases)!
	for mode in [['-no-parallel'], []string{}] {
		check_synthetic_drop_builds(path, cases, [
			['-ownership', ...mode],
			['-ownership', '-autofree', ...mode],
		])
	}
}

fn test_ownership_synthetic_drop_keeps_generic_callees_of_drop() {
	root := os.join_path(os.vtmp_dir(), 'ownership_synthetic_generic_drop_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	cases := {
		'map_literal_overwrite': SyntheticDropCase{generic_drop_prelude + map_literal_overwrite_main, 'drop 1\n1'}
		'container_overwrite':   SyntheticDropCase{generic_drop_prelude + container_overwrite_main, 'drop 1\ndrop 2\n0\ndrop 10\ndrop 11\ndrop 3\n0'}
		'generic_map':           SyntheticDropCase{generic_drop_prelude + generic_map_main, 'drop 1\ndrop 1\n1'}
	}
	path := write_synthetic_drop_cases(root, cases)!
	check_synthetic_drop_builds(path, cases, [['-ownership', '-no-parallel'], ['-ownership']])
}
