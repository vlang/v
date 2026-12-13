module c

import os
import v.pref

fn windows_entry_point_gen(subsystem pref.Subsystem, c_flags []string) FlatGen {
	mut g := FlatGen.new()
	g.set_target(pref.target_from('windows', 'amd64') or { panic(err) })
	g.set_subsystem(subsystem)
	g.c_flags = c_flags
	return g
}

fn test_windows_entry_point_uses_gui_subsystem_for_gdi32() {
	mut g := windows_entry_point_gen(.auto, ['-lgdi32'])
	declaration := g.c_main_declaration(false)
	assert declaration.starts_with('int WINAPI wWinMain(')
	assert g.generated_windows_gui_entry_point()? == true
	assert declaration.contains('GetCommandLineW()')
	assert declaration.contains('CommandLineToArgvW(full_cmd_line, &argc)')
	assert declaration.contains('AttachConsole(ATTACH_PARENT_PROCESS)')
	assert declaration.contains('freopen_s(&res_fp, "NUL", "w", stderr)')
}

fn test_windows_entry_point_honors_console_attribute_and_subsystem() {
	mut auto := windows_entry_point_gen(.auto, ['-lgdi32'])
	assert auto.c_main_declaration(true).starts_with('int wmain(')
	assert auto.generated_windows_gui_entry_point()? == false

	mut console := windows_entry_point_gen(.console, ['-lgdi32'])
	assert console.c_main_declaration(false).starts_with('int wmain(')
	assert console.generated_windows_gui_entry_point()? == false

	mut windows := windows_entry_point_gen(.windows, []string{})
	windows_declaration := windows.c_main_declaration(true)
	assert windows_declaration.starts_with('int WINAPI wWinMain(')
	assert windows.generated_windows_gui_entry_point()? == true
	assert windows_declaration.contains('AllocConsole()')
}

fn test_windows_entry_point_defaults_to_console() {
	mut g := windows_entry_point_gen(.auto, []string{})
	assert g.c_main_declaration(false).starts_with('int wmain(')
	assert g.generated_windows_gui_entry_point()? == false
}

fn test_windows_tests_keep_graphics_library_diagnostics_capturable() {
	root := os.join_path(os.vtmp_dir(), 'windows_test_console_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'capture_test.v')
	os.write_file(source, 'module main

#flag windows -lgdi32

fn test_captured_failure() {
	println("captured test stdout")
	eprintln("captured test stderr")
	assert false, "captured test assertion"
}
')!
	for subsystem in ['auto', 'console', 'windows'] {
		output := os.join_path(root, '${subsystem}.c')
		generated := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-gc', 'none', '-os',
			'windows', '-arch', 'amd64', '-subsystem', subsystem, '-run-only', 'test_captured_failure',
			'-o', output, source])
		assert generated.exit_code == 0, generated.output
		code := os.read_file(output)!
		if subsystem == 'windows' {
			assert code.contains('int WINAPI wWinMain('), 'explicit Windows subsystem must keep its GUI entry'
			assert code.contains('AttachConsole(ATTACH_PARENT_PROCESS)'), 'explicit GUI tests should keep the normal console attachment'
			assert !code.contains('AllocConsole()'), 'explicit GUI tests should not create a console'
		} else {
			assert code.contains('int wmain('), '${subsystem} tests must use the console entry'
			assert !code.contains('int WINAPI wWinMain('), '${subsystem} tests must not use the GUI entry'
			assert !code.contains('freopen_s(&res_fp,'), '${subsystem} tests must preserve captured streams'
		}
	}
	$if windows {
		output := os.join_path(root, 'capture_test.exe')
		compiled := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-gc', 'none', '-cc',
			@CCOMPILER, '-subsystem', 'auto', '-run-only', 'test_captured_failure', '-skip-running',
			'-o', output, source])
		assert compiled.exit_code == 0, compiled.output
		ran := os.exec([output])
		assert ran.exit_code == 1, ran.output
		for marker in ['captured test stdout', 'captured test stderr', 'captured test assertion'] {
			assert ran.output.contains(marker), ran.output
		}
	}
}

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
