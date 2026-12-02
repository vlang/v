module driver

import os
import v.parser
import v.pref
import v.types

fn test_native_backends_reject_reachable_shared_parameters() {
	path := os.join_path(os.vtmp_dir(), 'native_shared_params_${os.getpid()}.v')
	defer {
		os.rm(path) or {}
	}
	os.write_file(path, 'module main
struct Counter {
mut:
	value int
}

fn update(shared counter Counter) {
	lock counter {
		counter.value += 1
	}
}

fn main() {}
')!
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	tc := types.TypeChecker.new(a)
	for backend in ['arm64', 'amd64'] {
		msg := unsupported_backend_error(a, tc, {
			'main':   true
			'update': true
		}, backend) or {
			panic('expected a diagnostic for ${backend}')
		}
		assert msg.contains('backend does not support shared function parameters')
		assert msg.starts_with('${path}:7:')
		if unexpected := unsupported_backend_error(a, tc, {
			'main': true
		}, backend) {
			assert false, unexpected
		}
	}
}
