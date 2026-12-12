module main

import os

fn test_pointer_sum_variant_as_from_struct_field() {
	dir := os.join_path(os.vtmp_dir(), 'sum_pointer_variant_field_as_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	os.write_file(path, 'struct AsLeaf {
    value int
}

struct AsOther {
    other int
}

type AsSum = &AsLeaf | &AsOther

struct AsHolder {
    start AsSum
}

fn read_holder(h AsHolder) int {
    match h.start {
        &AsLeaf {
            leaf := h.start as &AsLeaf
            return leaf.value
        }
        else {}
    }
    return -1
}

fn main() {
    leaf := AsLeaf{value: 7}
    h := AsHolder{start: AsSum(&leaf)}
    println(read_holder(h))
}
')!
	result := os.exec([@VEXE, '-nocache', 'run', path])
	assert result.exit_code == 0, result.output
	assert result.output.contains('7'), result.output
}
