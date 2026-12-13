import os
import datatypes

// A generic struct that stores `map[T]...`, such as `datatypes.Set[T]`, must
// reject a struct `T` when a generic function body instantiates it. The map
// would otherwise hash and compare only the first bytes of the key (#33917).
fn test_generic_struct_literals_reject_struct_map_keys_in_generic_bodies() {
	root := os.join_path(os.vtmp_dir(), 'generic_struct_map_keys_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import datatypes

struct Point {
	x int
	y int
}

struct Box[T] {
	m map[T]int
}

fn count[T](items []T) int {
	mut set := datatypes.Set[T]{}
	for item in items {
		set.add(item)
	}
	return set.size()
}

fn boxed[T](item T) int {
	b := Box[T]{}
	return b.m.len
}

fn sets[T](item T) int {
	a := []datatypes.Set[T]{len: 1}
	return a.len
}

fn by_name[T](item T) int {
	m := map[string]datatypes.Set[T]{}
	return m.len
}

fn main() {
	println(count([Point{ x: 12, y: 12 }, Point{ x: 12, y: 100 }]))
	println(boxed(Point{}))
	println(sets(Point{}))
	println(by_name(Point{}))
}
')!
	output := os.join_path(root, 'out.c')
	result := os.execute('${os.quoted_path(@VEXE)} -o ${os.quoted_path(output)} ${os.quoted_path(source)}')
	assert result.exit_code == 1, result.output
	assert !os.exists(output), result.output
	assert result.output.contains('map key type `Point` not supported'), result.output
	// Each generic function above is rejected on its own.
	for name in ['count', 'boxed', 'sets', 'by_name'] {
		only := os.join_path(root, '${name}.v')
		os.write_file(only, os.read_file(source)!.replace('\tprintln(', '\t// println(').replace('\t// println(${name}(',
			'\tprintln(${name}('))!
		res := os.execute('${os.quoted_path(@VEXE)} -o ${os.quoted_path(output)} ${os.quoted_path(only)}')
		assert res.exit_code == 1, '${name}: ${res.output}'
		assert res.output.contains('map key type `Point` not supported'), '${name}: ${res.output}'
	}
}

fn sized_sets[T](item T) int {
	a := []datatypes.Set[T]{len: 2}
	m := map[string]datatypes.Set[T]{}
	return a.len + m.len
}

enum Color {
	red
	blue
}

type Num = int

fn set_size[T](items []T) int {
	mut set := datatypes.Set[T]{}
	for item in items {
		set.add(item)
	}
	return set.size()
}

fn test_generic_sets_keep_supported_key_types() {
	assert set_size([1, 2, 2]) == 2
	assert set_size(['a', 'b', 'a']) == 2
	assert set_size([Color.red, .blue, .red]) == 2
	assert set_size([Num(1), Num(1)]) == 1
	assert set_size([1.5, 2.5]) == 2
	assert sized_sets(1) == 2
	assert sized_sets('a') == 2
}
