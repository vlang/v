module main

import os
import v.cmdexec

// A V export is visible in generated C regardless of the Windows toolchain.
fn test_windows_dll_export_attribute_for_each_c_compiler() {
	root := os.join_path(os.vtmp_dir(), 'windows_dll_export_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'lib.v')
	os.write_file(source, 'module lib

@[export: "answer"]
pub fn answer() int {
	return 42
}
') or { panic(err) }
	dllexport := '__declspec(dllexport) int (answer)(void)'
	for cc in ['tcc', 'gcc', 'msvc'] {
		c_file := os.join_path(root, 'lib_${cc}.c')
		res := cmdexec.run_in_merged_with_env(@VEXE, ['-os', 'windows', '-arch', 'amd64', '-cc',
			cc, '-shared', '-o', c_file, source], '', {
			'VFLAGS': ''
		})
		assert res.exit_code == 0, '${cc}: ${res.output}'
		code := os.read_file(c_file) or { panic(err) }
		assert code.contains(dllexport), cc
		assert code.contains('BOOL WINAPI DllMain(HINSTANCE instance, DWORD reason, LPVOID reserved)'), cc
		assert code.contains('reason == DLL_PROCESS_DETACH && reserved == NULL'), cc
		assert code.contains('GetProcAddress(GetModuleHandleA("kernel32.dll"), "FlsFree")'), cc
		assert code.contains('g_panic_state_slot_cleanup();'), cc
		assert code.contains('_v_tinyc_windows_thread_local_cleanup();'), cc
	}
}

fn test_windows_shared_library_keeps_custom_dllmain() {
	root := os.join_path(os.vtmp_dir(), 'windows_custom_dllmain_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'custom.c.v')
	os.write_file(source, 'module main

pub type C.BOOL = int
pub type C.DWORD = u32
pub type C.HINSTANCE = voidptr
pub type C.LPVOID = voidptr

fn C._vinit_caller()
fn C._vcleanup_caller()

@[export: "DllMain"]
pub fn dll_main(instance C.HINSTANCE, reason C.DWORD, reserved C.LPVOID) C.BOOL {
	_ = instance
	if reason == C.DWORD(1) {
		C._vinit_caller()
	} else if reason == C.DWORD(0) && reserved == unsafe { nil } {
		C._vcleanup_caller()
	}
	return C.BOOL(1)
}
') or { panic(err) }
	output := os.join_path(root, 'custom.c')
	result := cmdexec.run_in_merged_with_env(@VEXE, ['-os', 'windows', '-arch', 'amd64',
		'-cc', 'tcc', '-shared', '-o', output, source], '', {
		'VFLAGS': ''
	})
	assert result.exit_code == 0, result.output
	code := os.read_file(output) or { panic(err) }
	assert !code.contains('BOOL WINAPI DllMain(HINSTANCE instance, DWORD reason, LPVOID reserved)')
	assert code.contains('_v_tinyc_windows_thread_local_cleanup();')
}
