module main

import os

fn test_nested_and_aliased_import_resolution() {
	path := os.join_path(os.vtmp_dir(), 'vagent_ir_imports_${os.getpid()}.v')
	os.write_file(path, "module main
import net.http
import os as sys
import net.urllib as urls

fn target() {
	println(http.status_from_int(sys.getpid()))
}

fn unused() {
	println(urls.path_escape('x'))
}
")!
	defer {
		os.rm(path) or {}
	}
	ir := build_agent_ir(path, 'target', false)!
	assert ir.imports == [ImportIr{'net.http', true}, ImportIr{'net.urllib', false},
		ImportIr{'os', true}]
	for callee in ['http.status_from_int', 'sys.getpid', 'urls.path_escape'] {
		assert ir.edges.any(it.callee == callee && it.resolution == 'external'), callee
	}
}
