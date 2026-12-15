module main

import os
import time

const struct_pointer_eq_root = os.join_path(os.vtmp_dir(),
	'struct_pointer_eq_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(struct_pointer_eq_root) or {}
}

fn struct_pointer_eq_test_body(generated string, name string) string {
	for line in generated.split_into_lines() {
		if line.contains(' ${name}(') && line.ends_with(' {') {
			return generated.all_after(line).all_before('\n}')
		}
	}
	panic('missing generated function ${name}')
}

fn struct_pointer_eq_codegen() !string {
	root := struct_pointer_eq_root
	os.mkdir_all(root)!
	path := os.join_path(root, 'main.v')
	c_path := os.join_path(root, 'main.c')
	os.write_file(path, '
struct Node {
mut:
	id    int
	count u64
}

struct Outer {
	inner Node
	tags  []string
}

fn index_of(list []&Node, targets []&Node) int {
	target := targets[0]
	for i := 0; i < list.len; i++ {
		if list[i] == target {
			return i
		}
	}
	return -1
}

fn same_locals(nodes []&Node) bool {
	a := nodes[0]
	b := nodes[1]
	return a == b
}

fn same_outer(outers []&Outer) bool {
	return outers[0] == outers[1]
}

fn same_value(list []&Node, value Node) bool {
	return list[0] == value
}

fn main() {
	a := &Node{
		id: 1
	}
	b := &Node{
		id: 1
	}
	o := &Outer{}
	println(index_of([a, b], [b]))
	println(same_locals([a, b]))
	println(same_outer([o, o]))
	println(same_value([a], Node{}))
}
')!
	shared_v3 := os.getenv('V3_TEST_UNIT_SHARED_V3')
	mut args := if shared_v3 != '' { [shared_v3] } else { [@VEXE] }
	args << ['-gc', 'none', '-o', c_path, path]
	compiled := os.exec(args)
	assert compiled.exit_code == 0, compiled.output
	return os.read_file(c_path)!
}

// Comparing struct pointers by value reads both pointees in place. Copying them into
// temps read every field, even after the first difference, so a scan over `[]&Node`
// raced with threads writing mutex-guarded fields of the other elements.
fn test_struct_pointer_eq_reads_pointees_without_copies() {
	generated := struct_pointer_eq_codegen()!
	index_of := struct_pointer_eq_test_body(generated, 'index_of')
	assert !index_of.contains('main__Node __'), index_of
	assert index_of.count('array_get(list, i)') == 1, index_of
	assert index_of.contains('(*__ptr_eq_lhs_'), index_of
	same_locals := struct_pointer_eq_test_body(generated, 'same_locals')
	assert !same_locals.contains('main__Node __'), same_locals
	assert same_locals.contains('((*a).id == (*b).id)'), same_locals
	same_outer := struct_pointer_eq_test_body(generated, 'same_outer')
	assert !same_outer.contains('main__Outer __'), same_outer
	assert same_outer.contains('__v3_struct_eq_'), same_outer
	same_value := struct_pointer_eq_test_body(generated, 'same_value')
	assert !same_value.contains('main__Node __'), same_value
}
