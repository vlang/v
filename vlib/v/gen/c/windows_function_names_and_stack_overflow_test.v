import os
import v.cmdexec
import v.modulecache

// The headerless and non-Windows probes use the default compiler when MSVC is inherited.
fn winapi_names_compile(args []string) os.Result {
	environment := if os.getenv('VFLAGS').contains('msvc') {
		{
			'VFLAGS': ''
		}
	} else {
		map[string]string{}
	}
	return cmdexec.run_in_merged_with_env(@VEXE, args, '', environment)
}

// winapi_names_project writes a program that links C functions of its own which
// share their names with Win32 APIs. The object ships no header, so V writes their
// prototypes itself.
fn winapi_names_project(name string) !string {
	root := os.join_path(os.vtmp_dir(), 'c_extern_winapi_names_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	os.write_file(os.join_path(root, 'v.mod'), "Module {\n\tname: 'winapi_names'\n}\n")!
	os.write_file(os.join_path(root, 'winapi_names.c'), 'int Sleep(int ms) { return ms + 1; }
int CloseHandle(int handle) { return handle * 2; }
int CreateFile(int flags) { return flags + 100; }
int GetFileInformationByHandle(void* handle, void* information) { return 42; }
')!
	os.write_file(os.join_path(root, 'main.v'), 'module main

#flag @VMODROOT/winapi_names.o

fn C.Sleep(ms int) int
fn C.CloseHandle(handle int) int
fn C.CreateFile(flags int) int
fn C.GetFileInformationByHandle(handle voidptr, information voidptr) i32

fn main() {
	println(C.Sleep(41))
	println(C.CloseHandle(21))
	println(C.CreateFile(1))
	println(C.GetFileInformationByHandle(unsafe { nil }, unsafe { nil }))
	create_file := voidptr(&C.CreateFile)
	println(create_file != unsafe { nil })
}
')!
	return root
}

fn test_program_owned_winapi_names_keep_their_meaning_off_windows() {
	root := winapi_names_project('generated')!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	for target_os in ['linux', 'macos'] {
		c_source := os.join_path(root, '${target_os}.c')
		result := winapi_names_compile(['-nocache', '-os', target_os, '-gc', 'none', '-o', c_source,
			source])
		assert result.exit_code == 0, result.output
		generated := os.read_lines(c_source)!
		// These program-owned names have no Win32 calling convention or suffix.
		for line in ['int Sleep(int ms);', 'int CloseHandle(int handle);', 'int CreateFile(int flags);',
			'i32 GetFileInformationByHandle(void* handle, void* information);',
			'\tprintln(int__str(CreateFile(1)));', '\tvoid* create_file = CreateFile;'] {
			assert line in generated, '${target_os}: ${line}'
		}
	}
}

fn test_windows_winapi_names_respect_sdk_ownership_and_headerless_prototypes() {
	root := os.join_path(os.vtmp_dir(), 'c_extern_real_winapi_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	// Windows owns these API names. Unlike the Unix custom-symbol fixture above,
	// these declarations and calls match the SDK ABI and can be syntax checked.
	program := 'module main

fn C.Sleep(ms u32)
fn C.CloseHandle(handle voidptr) i32
fn C.CreateFile(name &u16, desired_access u32, share_mode u32, security voidptr,
	creation u32, flags u32, template_file voidptr) voidptr
fn C.GetFileInformationByHandle(handle voidptr, information voidptr) i32

fn main() {
	C.Sleep(1)
	C.CloseHandle(unsafe { nil })
	C.GetFileInformationByHandle(unsafe { nil }, unsafe { nil })
	file := C.CreateFile(unsafe { nil }, 0, 0, unsafe { nil }, 3, 0, unsafe { nil })
	println(file == unsafe { nil })
	file_proc := voidptr(&C.CreateFile)
	println(file_proc != unsafe { nil })
}
'
	for with_headers in [false, true] {
		os.write_file(source, if with_headers {
			'#include <windows.h>\n' + program
		} else {
			program
		})!
		c_source := os.join_path(root, 'windows_${with_headers}.c')
		mut args := ['-nocache', '-os', 'windows', '-gc', 'none']
		if !with_headers {
			// The Windows overflow reporter includes the SDK; disable it to exercise
			// the headerless declarations independently of that runtime helper.
			args << ['-d', 'no_segfault_handler']
		}
		args << ['-o', c_source, source]
		result := winapi_names_compile(args)
		assert result.exit_code == 0, result.output
		generated := os.read_lines(c_source)!
		for declaration in ['void WINAPI Sleep(u32 ms);', 'i32 WINAPI CloseHandle(void* handle);',
			'void* WINAPI CreateFileW(u16* name, u32 desired_access, u32 share_mode, void* security, ' +
				'u32 creation, u32 flags, void* template_file);',
			'i32 WINAPI GetFileInformationByHandle(void* handle, void* information);'] {
			assert (declaration in generated) == !with_headers, '${with_headers}: ${declaration}'
		}
		assert generated.any(it.starts_with('\tvoid* file = CreateFileW(')), c_source
		assert '\tvoid* file_proc = CreateFileW;' in generated, c_source
		cc_name := $if windows { 'gcc' } $else { 'x86_64-w64-mingw32-gcc' }
		if cc := os.find_abs_path_of_executable(cc_name) {
			checked := os.exec([cc, '-fsyntax-only', c_source])
			assert checked.exit_code == 0, checked.output
		}
	}
}

fn test_program_links_its_own_c_functions_named_like_win32_apis() {
	$if windows {
		// <windows.h> is part of every Windows translation unit and owns these names.
		return
	}
	root := winapi_names_project('linked')!
	defer { os.rmdir_all(root) or {} }
	// Portable output must also keep these program-owned declarations outside
	// Windows guards, or compiling the generated C loses their prototypes.
	for mode in ['native', 'cross'] {
		executable := os.join_path(root, 'program_${mode}')
		mut args := ['-nocache', '-gc', 'none']
		if mode == 'cross' {
			args << '-cross'
		}
		args << ['-o', executable, os.join_path(root, 'main.v')]
		build := winapi_names_compile(args)
		assert build.exit_code == 0, '${mode}: ${build.output}'
		run := os.exec([executable])
		assert run.exit_code == 0, '${mode}: ${run.output}'
		assert run.output.split_into_lines() == ['42', '42', '101', '42', 'true'], '${mode}: ${run.output}'
	}
}

fn test_main_functions_compile_with_windows_header_macros() {
	// A Windows `clang` usually targets the MSVC ABI, which V cannot build Windows
	// programs with, so use the MinGW gcc there.
	cc := os.find_abs_path_of_executable($if windows { 'gcc' } $else { 'clang' }) or { return }
	dir := os.join_path(os.vtmp_dir(), 'windows_macro_functions_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.v')
	binary := os.join_path(dir, if os.user_os() == 'windows' { 'main.exe' } else { 'main' })
	os.write_file(source, 'fn near(a f64, b f64) bool { return a - b < 0.001 && b - a < 0.001 }
fn far(a int) int { return a + 1 }
fn pascal(a int) int { return a + 2 }
fn cdecl(a int) int { return a + 3 }
fn small(a int) int { return a + 4 }
struct Sizes { small u32 hyper u32 }
fn total(small u32, hyper u32) u32 { sizes := Sizes{ small: small, hyper: hyper } return sizes.small + sizes.hyper }
fn main__near(a f64, b f64) bool { return a + b > 10.0 }
fn main__far(a int) int { return a + 101 }
fn main__pascal(a int) int { return a + 102 }
fn main__cdecl(a int) int { return a + 103 }
fn __v3_internal_symbol_macro_far(a int) int { return a + 201 }
fn apply(callback fn (int) int, value int) int { return callback(value) }
fn apply_near(callback fn (f64, f64) bool) bool { return callback(1.0, 1.0005) }
fn main() {
	assert near(1.0, 1.0005)
	assert far(1) == 2
	assert pascal(1) == 3
	assert cdecl(1) == 4
	assert small(1) == 5
	assert total(2, 3) == 5
	hyper := u64(7)
	assert hyper == 7
	assert apply_near(near)
	assert apply(far, 2) == 3
	assert apply(pascal, 2) == 4
	assert apply(cdecl, 2) == 5
	assert !main__near(1.0, 1.0005)
	assert main__far(1) == 102
	assert main__pascal(1) == 103
	assert main__cdecl(1) == 104
	assert !apply_near(main__near)
	assert apply(main__far, 2) == 103
	assert apply(main__pascal, 2) == 104
	assert apply(main__cdecl, 2) == 105
	assert __v3_internal_symbol_macro_far(1) == 202
	assert apply(__v3_internal_symbol_macro_far, 2) == 203
	println("ok")
}
')!
	compiled := os.exec([@VEXE, '-nocache', '-gc', 'none', '-cc', cc, '-cflags',
		'-Dnear= -Dfar= -Dpascal=__stdcall -Dcdecl= -Dsmall=char -Dhyper=double', '-o', binary,
		source])
	assert compiled.exit_code == 0, compiled.output
	ran := os.exec([binary])
	assert ran.exit_code == 0, ran.output
	assert ran.output.trim_space() == 'ok', ran.output
}

// run_windows_stack_probe preserves the flags of the requested target compiler.
fn run_windows_stack_probe(args []string) os.Result {
	// The generated C is checked against the MinGW SDK.
	environment := if os.getenv('VFLAGS').contains('msvc') {
		{
			'VFLAGS': ''
		}
	} else {
		map[string]string{}
	}
	return cmdexec.run_in_merged_with_env(@VEXE, args, '', environment)
}

const mock_windows_stack_overflow_api = r'
#define WINAPI
#define CALLBACK
#define NULL ((void*)0)
#define EXCEPTION_STACK_OVERFLOW 0xC00000FD
#define EXCEPTION_CONTINUE_SEARCH 0
#define STD_ERROR_HANDLE ((DWORD)-12)
typedef unsigned long ULONG;
typedef unsigned long DWORD;
typedef ULONG* PULONG;
typedef int BOOL;
typedef long LONG;
typedef void (*FARPROC)(void);
typedef struct { DWORD ExceptionCode; } EXCEPTION_RECORD;
typedef struct { EXCEPTION_RECORD* ExceptionRecord; } EXCEPTION_POINTERS;
static int mock_reservations;
static int mock_registrations;
static LONG (*mock_handler)(EXCEPTION_POINTERS*);
static int mock_writes;
static int mock_message_matches;
static int mock_terminations;
static unsigned mock_exit_code;
static inline BOOL mock_stack_guarantee(PULONG size) {
	if (*size == 64 * 1024) ++mock_reservations;
	return 1;
}
static inline void* GetModuleHandleW(const void* name) { return NULL; }
static inline FARPROC GetProcAddress(void* module, const char* name) {
	return (FARPROC)mock_stack_guarantee;
}
static inline void* AddVectoredExceptionHandler(ULONG first, LONG (*handler)(EXCEPTION_POINTERS*)) {
	if (first == 1 && handler != NULL) {
		++mock_registrations;
		mock_handler = handler;
	}
	return NULL;
}
static inline void* GetStdHandle(DWORD handle) { return NULL; }
static inline BOOL WriteFile(void* handle, const void* buffer, DWORD size, DWORD* written, void* overlapped) {
	static const char expected[] = "V panic: stack overflow\n";
	const char* message = (const char*)buffer;
	++mock_writes;
	mock_message_matches = size == sizeof(expected) - 1;
	for (DWORD i = 0; mock_message_matches && i < size; ++i) {
		if (message[i] != expected[i]) mock_message_matches = 0;
	}
	*written = size;
	return 1;
}
static inline void* GetCurrentProcess(void) { return NULL; }
static inline BOOL TerminateProcess(void* process, unsigned code) {
	++mock_terminations;
	mock_exit_code = code;
	return 1;
}
'

const mock_windows_stack_overflow_program = r'
#include "segfault_handler_windows.h"
int main(void) {
	v_install_windows_stack_overflow_handler();
	v_windows_set_stack_guarantee();
	if (mock_reservations != 2 || mock_registrations != EXPECT_REGISTRATIONS) return 1;
	if (EXPECT_REGISTRATIONS == 1) {
		EXCEPTION_RECORD record = {0xE0123456};
		EXCEPTION_POINTERS exception = {&record};
		if (mock_handler(&exception) != EXCEPTION_CONTINUE_SEARCH) return 2;
		if (mock_writes != 0 || mock_terminations != 0) return 3;
		record.ExceptionCode = EXCEPTION_STACK_OVERFLOW;
		mock_handler(&exception);
		if (mock_writes != 1 || !mock_message_matches) return 4;
		if (mock_terminations != 1 || mock_exit_code != 1) return 5;
	} else if (mock_handler != NULL || mock_writes != 0 || mock_terminations != 0) {
		return 6;
	}
	return 0;
}
'

fn run_preprocessed_stack_probe(cc string, dir string, source string, name string, mut checked_programs map[string]bool) ! {
	if source in checked_programs {
		return
	}
	input := os.join_path(dir, 'installer_${name}.i')
	binary := os.join_path(dir, 'installer_${name}.exe')
	os.write_file(input, source)!
	compiled := os.exec([cc, '-Wall', '-Werror', input, '-o', binary])
	assert compiled.exit_code == 0, '${name}: ${compiled.output}'
	result := os.exec([binary])
	assert result.exit_code == 0, '${name}: ${result.output}'
	checked_programs[source] = true
}

fn test_windows_stack_overflow_installer_leaves_sanitizers_in_control() ! {
	cc_name := $if windows { 'gcc' } $else { 'cc' }
	cc := os.find_abs_path_of_executable(cc_name) or { return }
	dir := os.join_path(os.vtmp_dir(), 'windows_stack_overflow_sanitizers_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	header_dir := os.join_path(@VEXEROOT, 'vlib', 'builtin')
	os.write_file(os.join_path(dir, 'windows.h'), mock_windows_stack_overflow_api)!
	configs := [
		['EXPECT_REGISTRATIONS 1'],
		['EXPECT_REGISTRATIONS 1', 'CUSTOM_DEFINE_no_backtrace 1'],
		['EXPECT_REGISTRATIONS 0', '__SANITIZE_ADDRESS__ 1'],
		['EXPECT_REGISTRATIONS 0', '__SANITIZE_THREAD__ 1'],
		['EXPECT_REGISTRATIONS 0', '__SANITIZE_HWADDRESS__ 1'],
		['EXPECT_REGISTRATIONS 0', '__SANITIZE_ADDRESS__ 1', 'CUSTOM_DEFINE_no_backtrace 1'],
	]
	// The preprocessor handles each source independently. The marker identifies
	// each program in its combined output.
	marker := 'v_stack_overflow_fixture_boundary'
	mut sources := []string{cap: configs.len}
	for i, defines in configs {
		path := os.join_path(dir, 'config_${i}.c')
		definitions := defines.map('#define ' + it).join('\n')
		os.write_file(path, '${definitions}\n${marker}\n#line 1 "installer.c"\n' +
			mock_windows_stack_overflow_program + '\n${marker}\n')!
		sources << path
	}
	processed := os.exec([cc, '-Wall', '-Werror', '-E', '-I', dir, '-I', header_dir, ...sources])
	assert processed.exit_code == 0, processed.output
	programs := processed.output.split(marker)
	assert programs.len == 2 * configs.len + 1, processed.output
	// Each configuration is preprocessed, but identical programs need only one runtime check.
	mut synthetic_programs := map[string]bool{}
	for i in 0 .. configs.len {
		program := programs[2 * i + 1]
		run_preprocessed_stack_probe(cc, dir, program.trim_space() + '\n', 'config_${i}', mut
			synthetic_programs)!
	}
	if clang := os.find_abs_path_of_executable('clang') {
		// Preprocess with real sanitizer features, then run the resulting installer
		// without requiring a sanitizer runtime or a native Windows host.
		mut feature_programs := map[string]bool{}
		feature_source := os.join_path(dir, 'installer_feature.c')
		for sanitizer in ['address', 'thread', 'memory', 'hwaddress'] {
			preprocessed := os.join_path(dir, 'installer_feature.i')
			os.write_file(feature_source, '#if !__has_feature(${sanitizer}_sanitizer)\n#error Expected an active Clang sanitizer feature\n#endif\n' +
				mock_windows_stack_overflow_program)!
			processed_feature := os.exec([clang, '-target', 'aarch64-unknown-linux-gnu', '-E',
				'-fsanitize=${sanitizer}', '-U__SANITIZE_ADDRESS__', '-U__SANITIZE_THREAD__',
				'-U__SANITIZE_HWADDRESS__', '-DEXPECT_REGISTRATIONS=0', '-I', dir, '-I', header_dir,
				feature_source, '-o', preprocessed])
			assert processed_feature.exit_code == 0, processed_feature.output
			program := os.read_file(preprocessed)!
			run_preprocessed_stack_probe(cc, dir, program, sanitizer, mut feature_programs)!
		}
	}
}

fn test_windows_stack_overflow_header_is_replicable() ! {
	header := os.read_file(os.join_path(@VEXEROOT, 'vlib', 'builtin',
		'segfault_handler_windows.h'))!
	assert modulecache.c_source_is_replicable(header)
	assert !modulecache.c_source_replicated_function_has_static_storage(header)
}

fn test_windows_stack_overflow_header_and_spawned_program_compile() ! {
	dir := os.join_path(os.vtmp_dir(), 'windows_stack_overflow_codegen_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.v')
	c_source := os.join_path(dir, 'main.c')
	os.write_file(source, 'fn recurse(n int) int { if n == 0 { return 0 }; return 1 + recurse(n - 1) }
fn main() { worker := spawn recurse(10000000); println(worker.wait()) }
')!
	for enabled in [true, false] {
		mut flags := ['-nocache', '-os', 'windows', '-gc', 'none']
		if !enabled {
			flags << ['-d', 'no_segfault_handler']
		}
		flags << ['-o', c_source, source]
		generated_result := run_windows_stack_probe(flags)
		assert generated_result.exit_code == 0, generated_result.output
		generated := os.read_file(c_source)!
		assert generated.contains('v_windows_set_stack_guarantee();') == enabled
		assert generated.contains('segfault_handler_windows.h') == enabled
		assert generated.contains('v_install_windows_stack_overflow_handler();') == enabled
		cc_name := $if windows { 'gcc' } $else { 'x86_64-w64-mingw32-gcc' }
		if cc := os.find_abs_path_of_executable(cc_name) {
			if enabled {
				// The complete runtime has existing MinGW warnings unrelated to exception
				// handling; check the header separately with warnings as errors.
				header := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'segfault_handler_windows.h')
				checked_header := os.exec([cc, '-Werror', '-Wall', '-fsyntax-only', '-x', 'c',
					header])
				assert checked_header.exit_code == 0, checked_header.output
			}
			compiled := os.exec([cc, '-fsyntax-only', c_source])
			assert compiled.exit_code == 0, compiled.output
		}
	}
}
