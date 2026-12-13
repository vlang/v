module c

import os
import time
import v.cmdexec
import v.flat
import v.pref
import v.types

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

fn windows_tcc_test_gen(ccompiler string, output_cross_c bool) FlatGen {
	mut g := FlatGen.new()
	g.a = &flat.FlatAst{}
	g.target = pref.target_from('windows', 'amd64') or { panic(err) }
	g.set_ccompiler(ccompiler)
	g.set_output_cross_c(output_cross_c)
	return g
}

// A unit generated for Windows TCC includes V's WinAPI atomic compatibility
// header, which includes <windows.h> itself, so it must use the system libc
// preamble: the standalone preamble's `typedef u32 DWORD;` and its SDK records
// are not compatible redeclarations of the SDK's own (vlang/tccbin windef.h:94,
// "incompatible redefinition of 'DWORD'").
fn test_windows_tcc_atomic_header_selects_the_system_preamble() {
	for ccompiler in ['tinyc', 'tcc', 'C:/v/thirdparty/tcc/tcc.exe', 'S:\\tools\\TCC\\tcc.exe'] {
		g := windows_tcc_test_gen(ccompiler, false)
		assert g.uses_windows_tcc_atomic_header(), ccompiler
		assert g.uses_windows_sdk_atomic_header(), ccompiler
		assert g.c_directives_use_system_libc(), ccompiler
	}
	// MSVC names `LONG` and the Interlocked functions in the prealloc helpers and
	// takes the WinAPI header behind a preprocessor choice, so it needs <windows.h>
	// first as well, but never the unconditional TCC include.
	msvc := windows_tcc_test_gen('msvc', false)
	assert !msvc.uses_windows_tcc_atomic_header()
	assert msvc.uses_windows_sdk_atomic_header()
	assert msvc.c_directives_use_system_libc()
	// Other compilers take the atomics from builtins and stay headerless.
	for ccompiler in ['', 'gcc', 'clang', 'C:/mingw64/bin/gcc.exe'] {
		g := windows_tcc_test_gen(ccompiler, false)
		assert !g.uses_windows_tcc_atomic_header(), ccompiler
		assert !g.uses_windows_sdk_atomic_header(), ccompiler
		assert !g.c_directives_use_system_libc(), ccompiler
	}
	// A portable snapshot leaves the choice to the C preprocessor.
	assert !windows_tcc_test_gen('tcc', true).uses_windows_sdk_atomic_header()
	assert !windows_tcc_test_gen('msvc', true).uses_windows_sdk_atomic_header()
	// Only Windows units include the WinAPI header.
	for ccompiler in ['tcc', 'msvc'] {
		mut linux := windows_tcc_test_gen(ccompiler, false)
		linux.target = pref.target_from('linux', 'amd64') or { panic(err) }
		assert !linux.uses_windows_sdk_atomic_header(), ccompiler
	}
}

// The driver's damaged-manual-header probe builds its own generator before C
// generation starts, so it has to reach the same preamble decision.
fn test_manual_header_probe_follows_the_windows_tcc_preamble_choice() {
	mut ast := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&ast)
	mut prefs := pref.new_preferences()
	prefs.target = pref.target_from('windows', 'amd64') or { panic(err) }
	for ccompiler in ['tinyc', 'tcc', 'C:/v/thirdparty/tcc/tcc.exe', 'msvc'] {
		prefs.ccompiler = ccompiler
		assert uses_manual_stdlib_c_headers(&ast, &tc, prefs, [], false), ccompiler
	}
	for ccompiler in ['', 'gcc', 'clang'] {
		prefs.ccompiler = ccompiler
		assert !uses_manual_stdlib_c_headers(&ast, &tc, prefs, [], false), ccompiler
	}
}

// The failing shape: a program that uses the builtin (so it is not a literal
// output program) and has no header of its own, built with the bundled TCC.
fn test_windows_tcc_builds_a_program_without_its_own_headers() ! {
	$if !windows {
		return
	}
	tcc := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	if !os.is_file(tcc) {
		eprintln('skipping: no bundled tcc at ${tcc}')
		return
	}
	root := os.join_path(os.vtmp_dir(), 'windows_tcc_atomic_preamble_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'hello.v')
	os.write_file(source, "fn main() { message := 'Hello, World!'; println(message) }\n")!
	c_file := os.join_path(root, 'hello.c')
	generated := cmdexec.run(@VEXE, ['-nocache', '-no-retry-compilation', '-cc', tcc, '-o', c_file,
		source])
	assert generated.exit_code == 0, generated.output
	code := os.read_file(c_file)!
	atomic_header := code.index('/thirdparty/stdatomic/win/atomic.h"') or {
		assert false, 'the Windows TCC unit must include the WinAPI atomic header'
		return
	}
	windows_header := code.index('#include <windows.h>') or {
		assert false, 'the Windows TCC unit must include <windows.h> itself'
		return
	}
	assert windows_header < atomic_header, 'windows.h must precede the atomic header'
	assert !code.contains('typedef u32 DWORD;'), 'the standalone SDK types must not be emitted'
	exe := os.join_path(root, 'hello.exe')
	compiled := cmdexec.run(@VEXE, ['-nocache', '-no-retry-compilation', '-cc', tcc, '-o', exe,
		source])
	assert compiled.exit_code == 0, compiled.output
	assert !compiled.output.contains('incompatible redefinition'), compiled.output
	run := cmdexec.run(exe, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'Hello, World!', run.output
}

// The MSVC side of the same preamble: a headerless unit named `LONG` and
// `InterlockedExchangeAdd` in the prealloc helpers with no <windows.h> in scope
// (C4013, C2065).
fn test_windows_msvc_builds_a_program_without_its_own_headers() ! {
	$if !windows {
		return
	}
	vswhere := os.join_path(os.getenv('ProgramFiles(x86)'), 'Microsoft Visual Studio', 'Installer',
		'vswhere.exe')
	if !os.is_file(vswhere) {
		eprintln('skipping: no Visual Studio installer at ${vswhere}')
		return
	}
	root := os.join_path(os.vtmp_dir(), 'windows_msvc_atomic_preamble_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'bare.v')
	os.write_file(source, 'fn main() {}\n')!
	// Build first: an installed but unusable Visual Studio is reported by the
	// driver before any C is compiled, and is a reason to skip, not to fail.
	exe := os.join_path(root, 'bare.exe')
	compiled := cmdexec.run(@VEXE, ['-nocache', '-no-retry-compilation', '-cc', 'msvc', '-o', exe,
		source])
	if compiled.exit_code != 0 && compiled.output.contains('MSVC')
		&& !compiled.output.contains('src.c(') {
		eprintln('skipping: MSVC is installed but not usable here: ${compiled.output}')
		return
	}
	assert compiled.exit_code == 0, compiled.output
	assert !compiled.output.contains('C4013'), compiled.output
	run := cmdexec.run(exe, [])
	assert run.exit_code == 0, run.output
	c_file := os.join_path(root, 'bare.c')
	generated := cmdexec.run(@VEXE, ['-nocache', '-no-retry-compilation', '-cc', 'msvc', '-o',
		c_file, source])
	assert generated.exit_code == 0, generated.output
	code := os.read_file(c_file)!
	windows_header := code.index('#include <windows.h>') or {
		assert false, 'the Windows MSVC unit must include <windows.h> itself'
		return
	}
	interlocked := code.index('InterlockedExchangeAdd(') or {
		assert false, 'the MSVC prealloc helpers must still be emitted'
		return
	}
	assert windows_header < interlocked, 'windows.h must precede the Interlocked helpers'
	assert !code.contains('typedef u32 DWORD;'), 'the standalone SDK types must not be emitted'
}
