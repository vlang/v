import os
import v.cmdexec

// The probes below build C for Windows with the default compiler, even when MSVC is inherited.
fn windows_h_compile(args []string) os.Result {
	environment := if os.getenv('VFLAGS').contains('msvc') {
		{
			'VFLAGS': ''
		}
	} else {
		map[string]string{}
	}
	return cmdexec.run_in_merged_with_env(@VEXE, args, '', environment)
}

fn windows_h_mingw() ?string {
	cc_name := $if windows { 'gcc' } $else { 'x86_64-w64-mingw32-gcc' }
	return os.find_abs_path_of_executable(cc_name) or { return none }
}

fn windows_h_project(name string) !string {
	root := os.join_path(os.vtmp_dir(), 'c_extern_winapi_windows_h_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	return root
}

// A module that links a library with `#flag` but includes no header gets V's own
// prototypes for its C functions. These Win32 APIs are declared by <windows.h> in
// every headed Windows unit, and V's types (bool, u32) conflict with the SDK's.
const windows_h_api_decls = 'fn C.FlushFileBuffers(h voidptr) bool
fn C.GetCurrentProcessId() u32
fn C.CreateFileMappingW(h voidptr, attrs voidptr, protect u32, maxhi u32, maxlo u32, name &u16) voidptr
fn C.MapViewOfFile(h voidptr, access u32, offhi u32, offlo u32, nbytes usize) voidptr
fn C.UnmapViewOfFile(addr voidptr) i32
fn C.CreateNamedPipeW(name &u16, open_mode u32, pipe_mode u32, max_instances u32, out_buf u32,
	in_buf u32, timeout u32, security voidptr) voidptr
fn C.GetEnvironmentVariableW(name &u16, buffer &u16, size u32) u32
fn C.WideCharToMultiByte(code_page u32, flags u32, wide &u16, wide_len i32, multi &u8, multi_len i32,
	default_char &u8, used_default &bool) i32
fn C.CreateEvent(attributes voidptr, manual_reset bool, initial_state bool, name &u16) voidptr
fn C.SetEvent(event voidptr) bool
fn C.lstrlen(s &u16) i32
'

const windows_h_api_calls = '	_ = C.FlushFileBuffers(unsafe { nil })
	_ = C.GetCurrentProcessId()
	mapping := C.CreateFileMappingW(unsafe { nil }, unsafe { nil }, 4, 0, 16, unsafe { nil })
	view := C.MapViewOfFile(mapping, 4, 0, 0, 16)
	_ = C.UnmapViewOfFile(view)
	_ = C.CreateNamedPipeW(unsafe { nil }, 3, 0, 1, 0, 0, 0, unsafe { nil })
	_ = C.GetEnvironmentVariableW(unsafe { nil }, unsafe { nil }, 0)
	_ = C.WideCharToMultiByte(65001, 0, unsafe { nil }, 0, unsafe { nil }, 0, unsafe { nil },
		unsafe { nil })
	event := C.CreateEvent(unsafe { nil }, true, false, unsafe { nil })
	_ = C.SetEvent(event)
	_ = C.lstrlen(unsafe { nil })
'

fn test_windows_h_owns_win32_apis_of_a_module_without_headers() {
	root := windows_h_project('headed')!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'module main\n\n#flag windows -lkernel32\n\n' + windows_h_api_decls +
		'\nfn main() {\n' + windows_h_api_calls + '}\n')!
	c_source := os.join_path(root, 'main.c')
	result := windows_h_compile(['-nocache', '-os', 'windows', '-o', c_source, source])
	assert result.exit_code == 0, result.output
	generated := os.read_lines(c_source)!
	assert '#include <windows.h>' in generated, c_source
	for name in ['FlushFileBuffers', 'GetCurrentProcessId', 'CreateFileMappingW', 'MapViewOfFile',
		'UnmapViewOfFile', 'CreateNamedPipeW', 'GetEnvironmentVariableW', 'WideCharToMultiByte',
		'CreateEvent', 'CreateEventW', 'SetEvent', 'lstrlen', 'lstrlenW'] {
		// Only a top-level line ending in `);` is a prototype; calls are indented.
		prototypes := generated.filter(!it.starts_with('\t') && it.ends_with(');')
			&& (it.contains(' ${name}(') || it.contains('*${name}(')))
		assert prototypes.len == 0, '${name}: ${prototypes}'
	}
	// Generic A/W names call the wide export, like the UNICODE macros of <windows.h>.
	assert generated.any(it.contains('CreateEventW(')), c_source
	assert generated.any(it.contains('lstrlenW(')), c_source
	if cc := windows_h_mingw() {
		checked := os.exec([cc, '-fsyntax-only', c_source])
		assert checked.exit_code == 0, checked.output
	}
}

fn test_win32_apis_get_winapi_prototypes_without_headers() {
	root := windows_h_project('headerless')!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	os.write_file(source, 'module main\n\n' + windows_h_api_decls + '\nfn main() {\n' +
		windows_h_api_calls + '}\n')!
	c_source := os.join_path(root, 'main.c')
	// The Windows overflow reporter includes the SDK; disable it to keep the unit headerless.
	result := windows_h_compile(['-nocache', '-os', 'windows', '-gc', 'none', '-d',
		'no_segfault_handler', '-o', c_source, source])
	assert result.exit_code == 0, result.output
	generated := os.read_lines(c_source)!
	assert '#include <windows.h>' !in generated, c_source
	// BOOL is four bytes wide, and the generic names link against their wide exports.
	for declaration in ['BOOL WINAPI FlushFileBuffers(void* h);',
		'u32 WINAPI GetCurrentProcessId(void);', 'i32 WINAPI UnmapViewOfFile(void* addr);',
		'BOOL WINAPI SetEvent(void* event);',
		'void* WINAPI CreateEventW(void* attributes, bool manual_reset, bool initial_state, u16* name);',
		'i32 WINAPI lstrlenW(u16* s);'] {
		assert declaration in generated, declaration
	}
	if cc := windows_h_mingw() {
		checked := os.exec([cc, '-fsyntax-only', c_source])
		assert checked.exit_code == 0, checked.output
	}
}

// vlib_win32_api_names returns the Win32-style (PascalCase, or `lstr*`) names of every
// `fn C.` declaration in vlib.
fn vlib_win32_api_names() []string {
	mut seen := map[string]bool{}
	for file in os.walk_ext(os.join_path(@VEXEROOT, 'vlib'), '.v') {
		content := os.read_file(file) or { continue }
		if !content.contains('fn C.') {
			continue
		}
		for line in content.split_into_lines() {
			decl := line.trim_space().trim_string_left('pub ')
			if !decl.starts_with('fn C.') {
				continue
			}
			name := decl['fn C.'.len..].all_before('(').trim_space()
			if name.len > 0 && (name[0].is_capital() || name.starts_with('lstr'))
				&& name.bytes().all(it.is_alnum() || it == `_`) {
				seen[name] = true
			}
		}
	}
	mut names := seen.keys()
	names.sort()
	return names
}

// Every Win32 API that vlib declares must be left to <windows.h>, or a module that
// copies the declaration without including a header fails to compile on Windows.
// A failure here names an API missing from c_winapi_extern_symbols (a WINAPI export)
// or c_windows_h_inline_symbols (a macro, intrinsic or inline function).
fn test_every_win32_api_declared_in_vlib_defers_to_windows_h() {
	cc := windows_h_mingw() or {
		eprintln('skipping: no MinGW compiler to read <windows.h>')
		return
	}
	names := vlib_win32_api_names()
	assert 'FlushFileBuffers' in names
	root := windows_h_project('vlib')!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	// A parameterless void prototype conflicts with any function <windows.h> declares.
	mut program := []string{}
	program << 'module main\n\n#flag windows -lkernel32\n'
	for name in names {
		program << 'fn C.${name}()'
	}
	program << '\nfn main() {\n\tmut apis := []voidptr{}'
	for name in names {
		program << '\tapis << voidptr(&C.${name})'
	}
	program << '\tprintln(apis.len)\n}\n'
	os.write_file(source, program.join('\n'))!
	c_source := os.join_path(root, 'main.c')
	result := windows_h_compile(['-nocache', '-os', 'windows', '-o', c_source, source])
	assert result.exit_code == 0, result.output
	// Check only the prototypes V wrote for these names: the address-of uses also
	// reach Unix-only macros such as FD_SET, which are undeclared on Windows.
	mut name_set := map[string]bool{}
	for name in names {
		name_set[name] = true
	}
	mut prototypes := []string{}
	for line in os.read_lines(c_source)! {
		if line.starts_with('void ') && line.ends_with('(void);') {
			name := line.all_before_last('(void);').all_after_last(' ').trim('()')
			if name in name_set {
				prototypes << line
			}
		}
	}
	assert prototypes.len > 0, c_source
	probe := os.join_path(root, 'probe.c')
	os.write_file(probe, '#define UNICODE\n#define _UNICODE\n#define WIN32_LEAN_AND_MEAN\n' +
		'#include <windows.h>\n' + prototypes.join('\n') + '\n')!
	checked := os.exec([cc, '-fsyntax-only', '-fmax-errors=0', probe])
	assert checked.exit_code == 0, checked.output
}
