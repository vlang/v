module main

import os
import v.astjson

fn test_chop_drops_nested_closing_braces_with_their_function() {
	path := os.join_path(os.vtmp_dir(), 'vagent_ir_nested_block_${os.getpid()}.v')
	source := "module main

fn unused(x int) {
	for i in 0 .. x {
		if i > 0 {
			println('}')
		}
	}
	// A trailing comment with a brace: }
}

fn main() {}
"
	os.write_file(path, source)!
	defer {
		os.rm(path) or {}
	}
	ir := build_agent_ir(path, 'main', false)!
	reached := reachable_from(ir, [ir.target.fn])
	residual, _ := chop_residual(astjson.parse(path), ir, reached, source.split_into_lines(), source)
	assert residual == 'module main\n\n\nfn main() {}\n'
}
