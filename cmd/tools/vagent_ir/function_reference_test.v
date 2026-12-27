module main

import os
import v.astjson

fn test_chop_retains_callbacks_and_constant_initializers() {
	path := os.join_path(os.vtmp_dir(), 'vagent_ir_references_${os.getpid()}.v')
	source := 'module main

const table = make_table()

fn main() {
	println(table.map(double))
}

fn make_table() []int {
	return [1, 2]
}

fn double(x int) int {
	return 2 * x
}

fn unused() int {
	return 0
}
'
	os.write_file(path, source)!
	defer {
		os.rm(path) or {}
	}
	ir := build_agent_ir(path, 'main', false)!
	reached := reachable_from(ir, [ir.target.fn])
	residual, _ := chop_residual(astjson.parse(path), ir, reached, source.split_into_lines(), source)
	for name in ['make_table', 'double'] {
		assert 'main.${name}' in ir.reachable
		assert residual.contains('fn ${name}(')
	}
	assert !residual.contains('fn unused(')
}
