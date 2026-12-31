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

type OuterPtr = &Outer
type OuterPtrB = OuterPtr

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

fn for_mut_matches(target &Node, mut list []&Node) bool {
	for mut x in list {
		if target == x {
			return true
		}
	}
	return false
}

fn for_mut_outer_matches(target &Outer, mut list []&Outer) bool {
	local := &Outer{
		inner: target.inner
		tags:  target.tags.clone()
	}
	for mut x in list {
		if local == x {
			return true
		}
	}
	return false
}

fn mut_param_matches(mut p &Outer, other &Outer) bool {
	local := &Outer{
		inner: other.inner
		tags:  other.tags.clone()
	}
	return local == p
}

fn for_mut_alias_matches(target &Outer, mut list []OuterPtr) bool {
	local := &Outer{
		inner: target.inner
		tags:  target.tags.clone()
	}
	for mut x in list {
		if local == x {
			return true
		}
	}
	return false
}

fn mut_alias_param_matches(mut p OuterPtr, other &Outer) bool {
	local := &Outer{
		inner: other.inner
		tags:  other.tags.clone()
	}
	return p == local
}

fn for_mut_multihop_alias_matches(target &Outer, mut list []OuterPtrB) bool {
	local_b := OuterPtrB(&Outer{
		inner: target.inner
		tags:  target.tags.clone()
	})
	for mut x in list {
		if local_b == x {
			return true
		}
	}
	return false
}

fn mut_multihop_alias_param_matches(mut p OuterPtrB, other &Outer) bool {
	local_b := OuterPtrB(&Outer{
		inner: other.inner
		tags:  other.tags.clone()
	})
	return p == local_b
}

fn multihop_alias_locals_match(a &Outer, b &Outer) bool {
	local_a := OuterPtrB(&Outer{
		inner: a.inner
		tags:  a.tags.clone()
	})
	local_b := OuterPtrB(&Outer{
		inner: b.inner
		tags:  b.tags.clone()
	})
	return local_a == local_b
}

fn main() {
	mut a := &Node{
		id: 1
	}
	b := &Node{
		id: 1
	}
	mut nodes := [a, b]
	o := &Outer{}
	mut outers := [o]
	mut outer_ptrs := [OuterPtr(o)]
	mut outer_ptr_bs := [OuterPtrB(o)]
	println(index_of([a, b], [b]))
	println(same_locals([a, b]))
	println(same_outer([o, o]))
	println(same_value([a], Node{}))
	println(for_mut_matches(a, mut nodes))
	println(for_mut_outer_matches(o, mut outers))
	println(mut_param_matches(mut outers[0], o))
	println(for_mut_alias_matches(o, mut outer_ptrs))
	println(mut_alias_param_matches(mut outer_ptrs[0], o))
	println(for_mut_multihop_alias_matches(o, mut outer_ptr_bs))
	println(mut_multihop_alias_param_matches(mut outer_ptr_bs[0], o))
	println(multihop_alias_locals_match(o, o))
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
	assert same_outer.contains('__v_struct_eq_'), same_outer
	same_value := struct_pointer_eq_test_body(generated, 'same_value')
	assert !same_value.contains('main__Node __'), same_value
	for_mut_matches := struct_pointer_eq_test_body(generated, 'for_mut_matches')
	assert for_mut_matches.contains('== *x'), for_mut_matches
	assert !for_mut_matches.contains('== x;'), for_mut_matches
	for_mut_outer := struct_pointer_eq_test_body(generated, 'for_mut_outer_matches')
	assert for_mut_outer.contains('= *x;') || for_mut_outer.contains('= (*x);'), for_mut_outer
	assert for_mut_outer.contains('__v_struct_eq_'), for_mut_outer
	assert !for_mut_outer.contains('(void*)(x)'), for_mut_outer
	mut_param := struct_pointer_eq_test_body(generated, 'mut_param_matches')
	assert mut_param.contains('= *p;') || mut_param.contains('= (*p);'), mut_param
	assert mut_param.contains('__v_struct_eq_'), mut_param
	assert !mut_param.contains('(void*)(p)'), mut_param
	for_mut_alias := struct_pointer_eq_test_body(generated, 'for_mut_alias_matches')
	assert for_mut_alias.contains('= *x;') || for_mut_alias.contains('= (*x);'), for_mut_alias
	assert for_mut_alias.contains('__v_struct_eq_'), for_mut_alias
	assert !for_mut_alias.contains('(void*)(x)'), for_mut_alias
	mut_alias_param := struct_pointer_eq_test_body(generated, 'mut_alias_param_matches')
	assert mut_alias_param.contains('= *p;') || mut_alias_param.contains('= (*p);'), mut_alias_param
	assert mut_alias_param.contains('__v_struct_eq_'), mut_alias_param
	assert !mut_alias_param.contains('(void*)(p)'), mut_alias_param
	for_mut_multihop := struct_pointer_eq_test_body(generated, 'for_mut_multihop_alias_matches')
	assert for_mut_multihop.contains('= *x;') || for_mut_multihop.contains('= (*x);'), for_mut_multihop
	assert for_mut_multihop.contains('__v_struct_eq_'), for_mut_multihop
	assert !for_mut_multihop.contains('&local_b'), for_mut_multihop
	assert !for_mut_multihop.contains('(void*)(x)'), for_mut_multihop
	mut_multihop_param := struct_pointer_eq_test_body(generated, 'mut_multihop_alias_param_matches')
	assert mut_multihop_param.contains('= *p;') || mut_multihop_param.contains('= (*p);'), mut_multihop_param
	assert mut_multihop_param.contains('__v_struct_eq_'), mut_multihop_param
	assert !mut_multihop_param.contains('&local_b'), mut_multihop_param
	assert !mut_multihop_param.contains('(void*)(p)'), mut_multihop_param
	multihop_locals := struct_pointer_eq_test_body(generated, 'multihop_alias_locals_match')
	assert multihop_locals.contains('__v_struct_eq_'), multihop_locals
	assert !multihop_locals.contains('&local_a'), multihop_locals
	assert !multihop_locals.contains('&local_b'), multihop_locals
}
