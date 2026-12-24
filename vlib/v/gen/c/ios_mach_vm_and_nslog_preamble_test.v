import os
import v.cmdexec

// The iOS SDK rejects <mach/mach_vm.h>, and the NSLog bridge that print/println
// call on iOS is declared by no included header, so the generated C must carry
// the V binding's prototype.
fn test_ios_preamble_omits_mach_vm_include_and_declares_wrapped_nslog() {
	root := os.join_path(os.vtmp_dir(), 'cgen_ios_nslog_${os.getpid()}')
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
		assert c_code.contains('#include <mach/mach.h>'), c_code
		assert !c_code.contains('#include <mach/mach_vm.h>'), c_code
		decl := c_code.index('void WrappedNSLog(') or { -1 }
		call := c_code.index('WrappedNSLog(s.str);') or { -1 }
		assert decl >= 0, c_code
		assert call > decl, 'WrappedNSLog is called before its declaration'
	}
	// A desktop Apple target keeps the include, so the check above is not vacuous.
	c_file := os.join_path(root, 'probe_macos.c')
	res := cmdexec.run(@VEXE, ['-os', 'macos', '-arch', 'amd64', '-gc', 'none', '-o', c_file, source])
	assert res.exit_code == 0, res.output
	c_code := os.read_file(c_file) or { panic(err) }
	assert c_code.contains('#include <mach/mach_vm.h>'), c_code
}
