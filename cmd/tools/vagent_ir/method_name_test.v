module main

import os

fn test_plain_call_resolves_to_function_even_when_method_is_declared_first() {
	path := os.join_path(os.vtmp_dir(), 'vagent_ir_method_name_${os.getpid()}.v')
	defer {
		os.rm(path) or {}
	}
	method := "fn (item Item) show() { println('method') }"
	function := "fn show() { println('function') }"
	for declarations in ['${method}\n${function}', '${function}\n${method}'] {
		os.write_file(path, 'struct Item {}\n${declarations}\nfn main() { show() }\n')!
		ir := build_agent_ir(path, 'main', false)!
		assert ir.edges.any(it.caller == 'main.main' && it.callee == 'main.show' && it.resolution == 'local')
		assert 'main.show' in ir.reachable
		assert 'main.Item.show' !in ir.reachable
		method_ir := build_agent_ir(path, 'Item.show', false)!
		assert method_ir.target.fn == 'main.Item.show'
	}
}
