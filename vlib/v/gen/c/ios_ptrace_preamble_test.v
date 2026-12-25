import os
import v.cmdexec

// The iOS SDKs have no sys/ptrace.h, so the POSIX preamble must not include it
// for iPhone or simulator targets.
fn test_ios_preamble_omits_ptrace_include() {
	root := os.join_path(os.vtmp_dir(), 'cgen_ios_ptrace_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'probe.v')
	os.write_file(source, 'module main

#include <stdlib.h>

fn C.rand() i32

fn main() {
	println(C.rand())
}
') or {
		panic(err)
	}
	// arm64 is the iPhone device and arm64 simulator; amd64 is the x86_64 simulator.
	for arch in ['arm64', 'amd64'] {
		c_file := os.join_path(root, 'probe_${arch}.c')
		res := cmdexec.run(@VEXE, ['-os', 'ios', '-arch', arch, '-gc', 'none', '-o', c_file, source])
		assert res.exit_code == 0, res.output
		c_code := os.read_file(c_file) or { panic(err) }
		// The rest of the POSIX preamble is still emitted; only ptrace is skipped.
		assert c_code.contains('#include <unistd.h>'), c_code
		assert !c_code.contains('#include <sys/ptrace.h>'), c_code
	}
	// A desktop Apple target keeps the guarded include, so the checks above are
	// not vacuous.
	c_file := os.join_path(root, 'probe_macos.c')
	res := cmdexec.run(@VEXE, ['-os', 'macos', '-arch', 'amd64', '-gc', 'none', '-o', c_file, source])
	assert res.exit_code == 0, res.output
	c_code := os.read_file(c_file) or { panic(err) }
	assert c_code.contains('#include <sys/ptrace.h>'), c_code
}
