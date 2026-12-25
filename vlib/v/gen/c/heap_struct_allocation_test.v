module main

import os

fn heap_allocation_generated_c(name string, source string) !string {
	root := os.join_path(os.vtmp_dir(), 'heap_struct_allocation_${name}_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'input.v')
	c_path := os.join_path(root, 'output.c')
	os.write_file(path, source)!
	// V1-hosted unit tests get a shared V3 compiler from their runner.
	shared_v3 := os.getenv('V3_TEST_UNIT_SHARED_V3')
	mut args := if shared_v3 != '' { [shared_v3] } else { [@VEXE] }
	args << ['-gc', 'none', '-o', c_path, path]
	compiled := os.exec(args)
	assert compiled.exit_code == 0, compiled.output
	return os.read_file(c_path)!
}

// A heap struct literal whose storage holds no pointers is allocated with
// memdup_noscan, so a conservative GC does not scan it. Anything reachable
// from the value that can hold a pointer keeps the scanned memdup.
fn test_heap_struct_literals_allocate_pointer_free_storage_unscanned() {
	generated := heap_allocation_generated_c('noscan', 'struct FlatNode {
	a u64
	b [4]u32
}

struct Node {
	name string
	value int
}

struct Outer {
	node Node
}

struct StringSlab {
	names [4]string
}

fn main() {
	flat := &FlatNode{}
	named := &Node{name: "x", value: 1}
	outer := &Outer{}
	slab := &StringSlab{}
	println(flat.a)
	println(named.value)
	println(outer.node.value)
	println(slab.names.len)
}
') or { panic(err) }
	assert generated.contains('main__FlatNode* flat = (main__FlatNode*)memdup_noscan('), generated
	assert generated.contains('main__Node* named = (main__Node*)memdup('), generated
	assert generated.contains('main__Outer* outer = (main__Outer*)memdup('), generated
	assert generated.contains('main__StringSlab* slab = (main__StringSlab*)memdup('), generated
}
