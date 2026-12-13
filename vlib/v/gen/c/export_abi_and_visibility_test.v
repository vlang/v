module c

import os
import v.pref

fn test_export_prefers_its_own_file_abi_and_keeps_first_fallback() ! {
	// A Windows `clang` usually targets the MSVC ABI, which V cannot build Windows programs
	// with, so use the MinGW gcc there.
	cc := os.find_abs_path_of_executable($if windows { 'gcc' } $else { 'clang' }) or { return }
	root := os.join_path(os.vtmp_dir(), 'export_local_abi_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'api.h'), 'int local_abi_increment(int value);\nint local_abi_consumer(void);\n')!
	os.write_file(os.join_path(root, 'consumer.c'), '#include "api.h"
#include <limits.h>
int local_abi_consumer(void) {
    return local_abi_increment(41) != 42 || local_abi_increment(-1234) != -1233 ||
        local_abi_increment(INT_MAX - 1) != INT_MAX;
}
')!
	os.write_file(os.join_path(root, 'main.v'), 'module main\nfn C.local_abi_consumer() i32\nfn main() { assert C.local_abi_consumer() == 0 }\n')!
	exported := "@[export: 'local_abi_increment']\nfn implementation(value int) int { return value + 1 }\n"
	exact := 'fn C.local_abi_increment(value i32) i32\n'
	broad := 'fn C.local_abi_increment(value i64) i64\n'
	preamble := 'module main\n#include "@DIR/api.h"\n#flag @DIR/consumer.c\n'
	for local_first in [false, true] {
		for declaration_first in [false, true] {
			local_name := if local_first { 'a_local.c.v' } else { 'z_local.c.v' }
			other_name := if local_first { 'z_other.c.v' } else { 'a_other.c.v' }
			local := if declaration_first { exact + exported } else { exported + exact }
			os.write_file(os.join_path(root, local_name), preamble + local)!
			os.write_file(os.join_path(root, other_name), 'module main\n' + broad)!
			built := os.exec([@VEXE, '-cc', cc, '-gc', 'none', '-nocache', '-no-retry-compilation',
				'run', root])
			assert built.exit_code == 0, built.output
			os.rm(os.join_path(root, local_name))!
			os.rm(os.join_path(root, other_name))!
		}
	}
	// Without a declaration beside the V definition, retain the existing first
	// declaration in that module, even when a broader declaration follows it.
	os.write_file(os.join_path(root, 'a_exact.c.v'), 'module main\n' + exact)!
	os.write_file(os.join_path(root, 'b_other.c.v'), 'module main\n' + broad)!
	os.write_file(os.join_path(root, 'z_export.c.v'), preamble + exported)!
	built := os.exec([@VEXE, '-cc', cc, '-gc', 'none', '-nocache', '-no-retry-compilation', 'run',
		root])
	assert built.exit_code == 0, built.output
}

// The export wrappers a `-shared` build emits carry the symbol visibility,
// and a PE linker ignores the ELF spelling of it. tcc, gcc and clang all
// accept `__declspec(dllexport)` on Windows, so every one of them must get it;
// MSVC was the only one that did, and a Windows DLL built with anything else
// silently exported nothing. Measured with a `@[export]` function linked from
// C: no Export Directory without this, the export present with it.
fn test_exported_symbol_attribute_marks_windows_shared_exports() {
	for cc in ['msvc', 'tcc', 'gcc', 'clang'] {
		mut g := FlatGen.new()
		g.is_shared = true
		g.ccompiler = cc
		g.set_target(pref.Target{ os: 'windows', pointer_bits: 64 })
		assert g.exported_symbol_attribute() == '__declspec(dllexport) ', '${cc} on Windows must dllexport shared wrappers'
	}
	// Anywhere else the ELF spelling is the right one, whatever the compiler.
	for target_os in ['linux', 'macos'] {
		mut g := FlatGen.new()
		g.is_shared = true
		g.ccompiler = 'gcc'
		g.set_target(pref.Target{ os: target_os, pointer_bits: 64 })
		assert g.exported_symbol_attribute() == '__attribute__((visibility("default"))) ', '${target_os} keeps the visibility attribute'
	}
	// And a static build marks nothing at all.
	mut g := FlatGen.new()
	g.set_target(pref.Target{ os: 'windows', pointer_bits: 64 })
	assert g.exported_symbol_attribute() == '', 'a static build exports nothing'
}
