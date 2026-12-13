import os
import v.cmdexec
import v.modulecache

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
