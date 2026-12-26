// The demo in-process backend is a small, readable example of the contract in
// `vlib/v/backend`. It emits a self-contained C program instead of translating
// the V input, which keeps it focused on the registry and the interface.
//
// Use it with a compiler built by the launcher:
//   v -backend-source examples/backend/inprocess_demo -b demo hello.v
module backend

import os
import v.pref
import v.backend as vbackend

// DemoBackend is the example backend.
pub struct DemoBackend {}

// new_backend returns the demo backend. The generated registry the launcher
// compiles into the on-demand compiler calls this function.
pub fn new_backend() vbackend.Backend {
	return DemoBackend{}
}

// api_version reports the backend contract this example implements.
pub fn (b DemoBackend) api_version() int {
	return vbackend.api_version
}

// name is the value `-b` uses to select this backend.
pub fn (b DemoBackend) name() string {
	return 'demo'
}

// supports accepts targets of the host OS: the emitted C uses the C library of
// the platform it runs on.
pub fn (b DemoBackend) supports(target pref.Target) bool {
	return target.os == pref.host_target().os
}

// generate writes a minimal C program and returns it as a `c_source` artifact.
// The driver then compiles it with the C toolchain.
pub fn (b DemoBackend) generate(ctx &vbackend.Context) !vbackend.Artifact {
	failure := os.getenv('V_DEMO_BACKEND_FAIL')
	if failure != '' && failure != 'cc' {
		return error('V_DEMO_BACKEND_FAIL is set')
	}
	c_path := if ctx.output_path.ends_with('.c') {
		ctx.output_path
	} else {
		ctx.output_path + '.demo.c'
	}
	source := if failure == 'cc' {
		'#error demo_compiler_diagnostic\n'
	} else {
		'#include <stdio.h>

int main(void) {
	printf("hello from the in-process demo backend\\n");
	return 0;
}
'
	}
	os.write_file(c_path, source) or {
		return error('cannot write `${c_path}`: ${err.msg()}')
	}
	return vbackend.Artifact{
		kind: .c_source
		path: c_path
	}
}
