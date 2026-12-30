module time

import os

#flag @VEXEROOT/vlib/time/testdata/windows_zoneinfo/lookup.c

$if !windows {
	#flag -I @VEXEROOT/vlib/time/testdata/windows_zoneinfo
}

fn C.v_time_test_windows_zoneinfo() i32

fn test_windows_zoneinfo_looks_up_optional_apis() {
	assert C.v_time_test_windows_zoneinfo() == 0
}

fn test_windows_zoneinfo_header_compiles_without_bool() ! {
	cc_name := $if windows { 'gcc' } $else { 'cc' }
	cc := os.find_abs_path_of_executable(cc_name) or { return }
	dir := os.join_path(os.vtmp_dir(), 'windows_zoneinfo_objc_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	// MinGW's <windows.h> leaves BOOL undefined in an Objective-C build: only WINBOOL exists.
	mock := os.read_file(os.join_path(@VEXEROOT, 'vlib', 'time', 'testdata', 'windows_zoneinfo',
		'windows.h'))!
	os.write_file(os.join_path(dir, 'windows.h'), mock.replace('BOOL', 'WINBOOL'))!
	source := os.join_path(dir, 'no_bool.c')
	os.write_file(source, '#include <windows.h>
HMODULE WINAPI GetModuleHandleA(const char *name);
FARPROC WINAPI GetProcAddress(HMODULE module, const char *name);
#include "zoneinfo_windows.h"
')!
	checked := os.exec([cc, '-Werror', '-fsyntax-only', '-I', dir, '-I',
		os.join_path(@VEXEROOT, 'vlib', 'time'), source])
	assert checked.exit_code == 0, checked.output
}
