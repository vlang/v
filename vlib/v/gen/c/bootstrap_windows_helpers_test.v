module c

import os
import time
import v.cmdexec

// The Windows bootstrap snapshot (`v -o vc/v_win.c -cross -os windows cmd/v`)
// links nothing external, so every native helper the compiler references has to
// arrive in the single C file. These tests pin that the four Windows core
// runtime sources arrive as definitions, not declarations.
//
// The failure this guards against published a snapshot that declared
// `v_toolcache_*`, `v_time_ticks_ms` and `v3_win_thread_*` but defined none of
// them, and every Windows CI job bootstrapping from it failed with
// `tcc: error: unresolved reference` before any program source was compiled.
fn bootstrap_windows_test_gen() &FlatGen {
	mut g := FlatGen.new()
	g.bootstrap_windows_runtime_helpers()
	return g
}

fn test_bootstrap_windows_helpers_define_the_toolcache_entries() {
	g := bootstrap_windows_test_gen()
	code := g.sb.str()
	// Each entry arrives with the parameter list its header spells, followed by
	// a body. A bare prototype would end the line with `;` instead.
	for name, params in {
		'v_toolcache_move_file_ex_w':       'const unsigned short *existing'
		'v_toolcache_create_file_w':        'const unsigned short *path'
		'v_toolcache_get_file_information': 'void *handle, void *information'
		'v_toolcache_close_handle':         'void *handle'
		'v_toolcache_file_is_disk':         'void *handle'
		'v_toolcache_read_file':            'void *handle, void *buffer'
		'v_toolcache_root_is_private':      'const unsigned short *path'
	} {
		signature := '${name}(${params}'
		start := code.index(signature) or { -1 }
		assert start >= 0, 'missing ${name}'
		tail := code[start + signature.len..]
		closing := tail.index(')') or { -1 }
		assert closing >= 0, 'unclosed ${name}'
		rest := tail[closing + 1..].trim_left(' \t\r\n')
		assert rest.starts_with('{'), '${name} is declared but never defined'
	}
}

fn test_bootstrap_windows_helpers_define_ticks_and_threads() {
	g := bootstrap_windows_test_gen()
	code := g.sb.str()
	assert code.contains('unsigned long long v_time_ticks_ms(void) {'), 'ticks helper has no body'
	assert code.contains('v3_win_thread_create('), 'missing v3_win_thread_create'
	assert code.contains('v3_win_thread_join('), 'missing v3_win_thread_join'
	assert code.contains('v3_win_thread_is_current('), 'missing v3_win_thread_is_current'
	assert code.contains('v_builtin_windows_stream('), 'missing v_builtin_windows_stream'
}

fn test_bootstrap_windows_helpers_carry_no_sdk_include() {
	g := bootstrap_windows_test_gen()
	code := g.sb.str()
	// The headerless path declares its own Win32 surface and the SDK spells
	// `DWORD` differently, so an SDK include here contradicts the preamble.
	assert !code.contains('#include <windows.h>'), 'an SDK include slipped into the bootstrap helpers'
	assert !code.contains('#include <aclapi.h>'), 'the aclapi include defeats the header fallback'
	assert !code.contains('#include "core_windows.h"'), 'the core facade must travel with the snapshot'
	assert !code.contains('#include "ticks_windows_api.h"'), 'the ticks facade must travel with the snapshot'
}

fn test_bootstrap_windows_helpers_force_the_acl_fallback() {
	g := bootstrap_windows_test_gen()
	code := g.sb.str()
	// With no `aclapi.h` in scope the header's own fallback declarations stand.
	// If the toolchain's header were included instead, its `DWORD` would clash
	// with the headerless preamble further down.
	assert code.contains('SE_FILE_OBJECT'), 'the ACL fallback never engaged'
}

// The toolcache scope macro must be emitted empty before the header: the
// header defines it `static` when unset, and cgen generates non-static
// prototypes for these symbols from the `fn C.` declarations, so a `static`
// definition would clash with them.
fn test_bootstrap_windows_toolcache_scope_stays_empty() {
	g := bootstrap_windows_test_gen()
	code := g.sb.str()
	define_pos := code.index('#define V_TOOLCACHE_WINDOWS_SCOPE\n') or { -1 }
	assert define_pos >= 0, 'the empty scope macro is missing'
	static_pos := code.index('#define V_TOOLCACHE_WINDOWS_SCOPE static') or { -1 }
	// The header text carries the `static` fallback, but it sits inside the
	// `#ifndef` the line above defeats, so it never takes effect.
	if static_pos >= 0 {
		assert static_pos > define_pos, 'the static fallback precedes the empty definition'
	}
}

fn test_bootstrap_windows_createfile_matches_os_spelling() {
	// `vlib/builtin/cfns.c.v` once spelled the security-attributes argument
	// `&u16` while `vlib/os` spelled it `voidptr`. Both prototypes reach the
	// same snapshot, so they must agree; the C type is opaque either way.
	builtin := os.read_file(os.join_path(@VEXEROOT, 'vlib', 'builtin', 'cfns.c.v')) or {
		panic(err)
	}
	assert builtin.contains('lpSecurityAttributes voidptr'), 'builtin CreateFile spelling drifted from vlib/os'
}

const bootstrap_windows_probe_root = os.join_path(os.vtmp_dir(),
	'bootstrap_windows_host_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(bootstrap_windows_probe_root) or {}
}

fn run_bootstrap_windows_probes() ! {
	cc := os.find_abs_path_of_executable('clang') or { return }
	dir := bootstrap_windows_probe_root
	passed := os.join_path(dir, 'passed')
	if os.is_file(passed) {
		return
	}
	os.mkdir_all(dir)!
	mut probes := bootstrap_windows_stream_sources()
	probes['acl'] = bootstrap_windows_acl_source()
	probes['alloca'] = bootstrap_windows_alloca_source(dir)!
	mut sources := []string{cap: probes.len + 1}
	mut declarations := ['#include <stdio.h>']
	mut calls := ['int main(void) {', ' int failed = 0;']
	for name, code in probes {
		source := os.join_path(dir, '${name}.c')
		os.write_file(source, code)!
		sources << source
		declarations << 'int check_${name}(void);'
		calls << ' if (check_${name}()) { fputs("${name} failed\\n", stderr); failed = 1; }'
	}
	calls << [' return failed;', '}']
	dispatch := os.join_path(dir, 'main.c')
	os.write_file(dispatch, declarations.join('\n') + '\n' + calls.join('\n') + '\n')!
	sources << dispatch
	binary := os.join_path(dir, 'probe.exe')
	compiled := os.exec([cc, '-std=c11', '-Werror=implicit-function-declaration',
		'-Werror=incompatible-pointer-types', ...sources, '-o', binary])
	assert compiled.exit_code == 0, compiled.output
	ran := os.exec([binary])
	assert ran.exit_code == 0, ran.output
	os.write_file(passed, '')!
}

fn test_bootstrap_windows_acl_values_match_sdk() ! {
	run_bootstrap_windows_probes()!
}

fn bootstrap_windows_acl_source() string {
	code := bootstrap_windows_test_gen().sb.str()
	acl := code.all_after('#define V_BOOTSTRAP_WIN_ACL\n').all_before('#endif')
	assert acl.len > 0
	// Pin the Win32 ABI independently of the headerless declarations. See
	// Microsoft's winnt.h: ACL_INFORMATION_CLASS, WELL_KNOWN_SID_TYPE and ACE types.
	// https://github.com/microsoft/win32metadata/blob/main/generation/WinSDK/RecompiledIdlHeaders/um/winnt.h
	mut assertions := ''
	for name, value in {
		'TokenUser':                               1
		'TokenOwner':                              4
		'AclSizeInformation':                      2
		'WinCreatorOwnerSid':                      3
		'WinLocalSystemSid':                       22
		'WinBuiltinAdministratorsSid':             26
		'ACCESS_ALLOWED_ACE_TYPE':                 0
		'ACCESS_ALLOWED_COMPOUND_ACE_TYPE':        4
		'ACCESS_ALLOWED_OBJECT_ACE_TYPE':          5
		'ACCESS_ALLOWED_CALLBACK_ACE_TYPE':        9
		'ACCESS_ALLOWED_CALLBACK_OBJECT_ACE_TYPE': 11
	} {
		assertions += '_Static_assert(${name} == ${value}, "${name} ABI");\n'
	}
	return 'typedef unsigned int DWORD; typedef unsigned short u16; typedef void* PSID;\n' +
		acl + assertions + 'int check_acl(void) { return 0; }\n'
}

fn test_bootstrap_windows_streams_reuse_crt_owned_file_objects() ! {
	run_bootstrap_windows_probes()!
}

fn bootstrap_windows_stream_sources() map[string]string {
	mut g := FlatGen.new()
	g.emit_bootstrap_windows_stdio()
	code := g.sb.str()
	emitted := bootstrap_windows_test_gen().sb.str()
	signature := 'void *v_builtin_windows_stream(unsigned int index) {'
	assert emitted.contains(signature)
	body := emitted.all_after(signature).all_before('\n}')
	stream_helper := signature + body + '\n}\n'
	// No descriptor or FILE allocation functions are linked into these probes.
	// The mock CRT owns the stream objects; all lookups must return those exact
	// addresses, including their existing buffers and descriptor associations.
	mut sources := map[string]string{}
	for variant in ['ucrt', 'tcc64', 'tcc32_dll', 'tcc32_crt'] {
		// The probe links against the C runtime of the host, and on Windows that
		// runtime defines these names itself (`__acrt_iob_func` in the UCRT), so a
		// mock with the same name is a duplicate symbol. Give each translation unit
		// its own mock and stream helper. The 32-bit TinyCC variants must not see
		// the host's _WIN64.
		mut defines := '#define __cdecl\n#define __acrt_iob_func mock_${variant}_acrt_iob_func\n#define __iob_func mock_${variant}_iob_func\n#define _iob mock_${variant}_iob\n#define _imp___iob mock_${variant}_imp_iob\n#define v_builtin_windows_stream ${variant}_windows_stream\n'
		if variant.starts_with('tcc32') {
			defines += '#undef _WIN64\n'
		}
		mut crt := ''
		mut expected := 'streams'
		if variant == 'ucrt' {
			crt = 'static int streams[3];\nvoid* __acrt_iob_func(unsigned int index) { return &streams[index]; }\n'
		} else {
			defines += '#define __TINYC__ 1\n'
			if variant == 'tcc64' {
				defines += '#define _WIN64 1\n'
				crt = 'static struct v_bootstrap_msvcrt_file streams[3];\nstruct v_bootstrap_msvcrt_file* __iob_func(void) { return streams; }\n'
			} else if variant == 'tcc32_crt' {
				defines += '#define _MSVCRT_ 1\n'
				crt = 'struct v_bootstrap_msvcrt_file _iob[3];\n'
				expected = '_iob'
			} else {
				crt = 'static struct v_bootstrap_msvcrt_file streams[3];\nstruct v_bootstrap_msvcrt_file (*_imp___iob)[] = &streams;\n'
			}
		}
		probe := 'int check_${variant}(void) { for (int n = 0; n < 100000; ++n) { for (unsigned int i = 0; i < 3; ++i) { if (v_builtin_windows_stream(i) != &${expected}[i]) return 1; } } return 0; }\n'
		sources[variant] = defines + code + stream_helper + crt + probe
	}
	return sources
}

fn test_windows_tcc_alloca_cannot_be_shadowed_by_v_locals() ! {
	run_bootstrap_windows_probes()!
}

fn bootstrap_windows_alloca_source(root string) !string {
	source := os.join_path(root, 'main.v')
	os.write_file(source, '@[aligned: 512]
struct Cell { value int }
fn ordinary(seed int) int {
	alloca := seed
	v_alloca := 8
	__v3_internal_symbol_libc_alloca := 9
	cell := Cell{value: alloca}
	return cell.value + alloca + v_alloca + __v3_internal_symbol_libc_alloca + int(uint(voidptr(&cell)) & 511)
}
fn staging(seed int) int {
	alloca := seed
	v_alloca := 8
	__v3_internal_symbol_libc_alloca := 9
	cell := if alloca == 7 { Cell{value: alloca} } else { Cell{value: 0} }
	return cell.value + alloca + v_alloca + __v3_internal_symbol_libc_alloca + int(uint(voidptr(&cell)) & 511)
}
fn main() { _ := ordinary(7); _ := staging(7) }
')!
	c_source := os.join_path(root, 'generated.c')
	// Pin the arch: on amd64 hosts the driver replaces `-cc tcc` with MinGW gcc for Windows targets,
	// which never takes the TinyCC alloca path. No MinGW exists for arm64, so tcc is kept.
	generated_result := cmdexec.run(@VEXE, ['-nocache', '-no-retry-compilation', '-os', 'windows',
		'-arch', 'arm64', '-cc', 'tcc', '-gc', 'none', '-o', c_source, source])
	assert generated_result.exit_code == 0, generated_result.output
	generated := os.read_file(c_source)!
	mut bodies := []string{}
	for name in ['ordinary', 'staging'] {
		signature := 'i64 ${name}(i64 seed) {'
		assert generated.contains(signature), signature
		body := signature + generated.all_after(signature).all_before('\n}') + '\n}\n'
		assert body.contains('alloca(sizeof(main__Cell)'), body
		bodies << body
	}
	// Run the actual TinyCC-mode bodies without requiring a Windows SDK. The object-like
	// macro renames both declarations and calls, preserving an alloca-local collision.
	return '#include <assert.h>
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include <string.h>
#undef alloca
#define alloca __builtin_alloca
typedef int64_t i64;
typedef struct __attribute__((aligned(512))) { i64 value; } main__Cell;
${bodies.join('\n')}
int check_alloca(void) {
	assert(ordinary(7) == 31);
	assert(staging(7) == 31);
	assert(staging(5) == 22);
	return 0;
}
'
}
