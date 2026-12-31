module main

import os
import v.astjson

fn test_chop_removes_attributes_and_docs_only_with_their_function() {
	path := os.join_path(os.vtmp_dir(), 'vagent_ir_attributes_${os.getpid()}.v')
	source := 'module main

@[inline] fn before() int { return 3 }
// helper is unused.
@[inline]
fn helper() int {
	return 1
}

struct Config {}

// kept is called by main.
@[inline]
fn kept() int {
	return 2
}

fn main() {
	println(before() + kept())
}
'
	os.write_file(path, source)!
	defer {
		os.rm(path) or {}
	}
	ir := build_agent_ir(path, 'main', false)!
	reached := reachable_from(ir, [ir.target.fn])
	residual, _ := chop_residual(astjson.parse(path), ir, reached, source.split_into_lines(), source)
	assert !residual.contains('helper')
	assert residual.count('@[inline]') == 2
	assert residual.contains('@[inline] fn before() int { return 3 }')
	assert residual.contains('struct Config {}')
	assert residual.contains('// kept is called by main.\n@[inline]\nfn kept()')
}
