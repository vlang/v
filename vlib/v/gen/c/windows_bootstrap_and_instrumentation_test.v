module c

import os
import time
import v.cmdexec
import v.flat
import v.token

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

fn test_coverage_json_escape_handles_every_control_character() {
	for code in 0 .. 32 {
		raw := [u8(code)].bytestr()
		expected := match code {
			8 { '\\b' }
			9 { '\\t' }
			10 { '\\n' }
			12 { '\\f' }
			13 { '\\r' }
			else { '\\u00${code:02x}' }
		}
		assert coverage_json_escape(raw) == expected
	}
	assert coverage_json_escape('quote" slash\\') == 'quote\\" slash\\\\'
}

fn test_coverage_points_keep_one_based_source_lines() {
	source := 'first\nsecond\nthird\n'
	path := os.join_path(os.temp_dir(), 'v3_coverage_source_${os.getpid()}.v')
	mut file_set := token.FileSet.new()
	mut file := file_set.add_file(path, source.len)
	file.index_lines(source)
	mut ast := flat.FlatAst.new()
	// The AST owns this File pointer for the lifetime of the test fixture.
	unsafe {
		ast.source_files[1] = file
	}
	mut g := FlatGen.new()
	g.a = &ast
	g.cur_fn_name = 'main.main'
	g.coverage_dir = os.join_path(os.temp_dir(), 'v3_coverage_${os.getpid()}')
	second_offset := source.index('second') or { panic('missing second line') }
	third_offset := source.index('third') or { panic('missing third line') }
	g.write_coverage_point(flat.Node{
		kind: .expr_stmt
		pos:  token.new_pos(1, 0)
	})
	g.write_coverage_point(flat.Node{
		kind: .expr_stmt
		pos:  token.new_pos(1, second_offset)
	})
	g.write_coverage_point(flat.Node{
		kind: .expr_stmt
		pos:  token.new_pos(1, second_offset + 1)
	})
	g.write_coverage_point(flat.Node{
		kind: .return_stmt
		pos:  token.new_pos(1, third_offset)
	})
	info := g.coverage_files[os.real_path(path)] or { panic('missing coverage metadata') }
	assert info.points == [1, 2, 3]
	assert info.counters == [0, 1, 2]
	assert g.coverage_counter_count == 3
	generated := g.sb.str()
	assert generated.count('_v3_cov[0]++;') == 1
	assert generated.count('_v3_cov[1]++;') == 2
	assert generated.count('_v3_cov[2]++;') == 1
}

fn test_coverage_user_text_is_not_embedded_in_c_format_strings() {
	dir := os.join_path(os.temp_dir(), 'v3_coverage_%s_${os.getpid()}')
	os.rmdir_all(dir) or {}
	defer {
		os.rmdir_all(dir) or {}
	}
	mut g := FlatGen.new()
	g.coverage_dir = dir
	g.coverage_build_options = '-d percent=%d'
	g.emit_coverage_support()
	generated := g.sb.str()
	escaped_dir := c_escape(dir)
	assert generated.contains('snprintf(cov_filename, sizeof(cov_filename), "%s/vcounters_v3_')
	assert generated.contains('.csv", "${escaped_dir}", cov_secs, cov_nsecs);')
	assert !generated.contains('"${escaped_dir}/vcounters_v3_')
	assert generated.contains('fprintf(cov_file, "# path: %s\\n", "${escaped_dir}");')
	assert generated.contains('fprintf(cov_file, "# build_options: %s\\n", "-d percent=%d");')
	assert generated.contains('unsigned long long cov_ms = __v_windows_now_ms();')
	assert !generated.contains('GetTickCount64()')
}

fn test_coverage_function_entry_records_a_counter_per_emitted_function() {
	source := 'fn alpha() int { return 1 }\nfn beta() int { return 2 }\n'
	path := os.join_path(os.temp_dir(), 'v3_coverage_fns_${os.getpid()}.v')
	mut file_set := token.FileSet.new()
	mut file := file_set.add_file(path, source.len)
	file.index_lines(source)
	mut ast := flat.FlatAst.new()
	// The AST owns this File pointer for the lifetime of the test fixture.
	unsafe {
		ast.source_files[1] = file
	}
	mut g := FlatGen.new()
	g.a = &ast
	g.coverage_dir = os.join_path(os.temp_dir(), 'v3_coverage_fns_${os.getpid()}')
	alpha_offset := source.index('alpha') or { panic('missing alpha') }
	beta_offset := source.index('beta') or { panic('missing beta') }
	g.cur_fn_name = 'alpha'
	g.write_coverage_function_entry(flat.Node{
		pos: token.new_pos(1, alpha_offset)
	}, 'main__alpha')
	// A generic instantiation is emitted again under another C name, so it is a
	// second function rather than the first one repeated.
	g.cur_fn_name = 'alpha'
	g.write_coverage_function_entry(flat.Node{
		pos: token.new_pos(1, alpha_offset)
	}, 'main__alpha_generic')
	// The same C name is the same function, and must not consume a counter.
	g.write_coverage_function_entry(flat.Node{
		pos: token.new_pos(1, alpha_offset)
	}, 'main__alpha')
	g.cur_fn_name = 'beta'
	g.write_coverage_function_entry(flat.Node{
		pos: token.new_pos(1, beta_offset)
	}, 'main__beta')
	info := g.coverage_files[os.real_path(path)] or { panic('missing coverage metadata') }
	assert info.functions.len == 3
	assert info.functions[0].name == 'alpha'
	assert info.functions[0].start_line == 1
	assert info.functions[0].counter == 0
	assert info.functions[1].name == 'alpha'
	assert info.functions[2].name == 'beta'
	assert info.functions[2].start_line == 2
	assert g.coverage_counter_count == 3
	generated := g.sb.str()
	assert generated.count('_v3_cov[0]++;') == 1
	assert generated.count('_v3_cov[1]++;') == 1
	assert generated.count('_v3_cov[2]++;') == 1
}

// Function entries are counters like any other, so a file with nothing but a
// function to enter still reports something.
fn test_coverage_function_entry_is_the_only_point_in_an_empty_body() {
	source := 'fn empty() {}\n'
	path := os.join_path(os.temp_dir(), 'v3_coverage_empty_${os.getpid()}.v')
	mut file_set := token.FileSet.new()
	mut file := file_set.add_file(path, source.len)
	file.index_lines(source)
	mut ast := flat.FlatAst.new()
	unsafe {
		ast.source_files[1] = file
	}
	mut g := FlatGen.new()
	g.a = &ast
	g.coverage_dir = os.join_path(os.temp_dir(), 'v3_coverage_empty_${os.getpid()}')
	g.cur_fn_name = 'main.empty'
	g.write_coverage_function_entry(flat.Node{
		pos: token.new_pos(1, 0)
	}, 'main__empty')
	info := g.coverage_files[os.real_path(path)] or { panic('missing coverage metadata') }
	assert info.points.len == 0
	assert info.functions.len == 1
	assert info.functions[0].name == 'main.empty'
}

fn coverage_runtime_args(cc string) []string {
	mut args := [@VEXE, '-cc', cc, '-cstrict', '-gc', 'none', '-nocache', '-no-retry-compilation']
	$if linux {
		if os.getenv('GITHUB_JOB') == 'sanitize-address-clang-without-gc' {
			args << ['-d', 'no_segfault_handler']
		}
	}
	return args
}

// The function counters go to a file of their own extension, so a reader that
// only knows line counters never sees a header it cannot parse.
fn test_coverage_function_hits_are_written_with_a_reader_of_their_own() {
	dir := os.join_path(os.temp_dir(), 'v3_coverage_split_${os.getpid()}')
	os.rmdir_all(dir) or {}
	defer {
		os.rmdir_all(dir) or {}
	}
	source := 'fn answer() int { return 6 * 7 }\nfn unused() int { return 0 }\n'
	path := os.join_path(dir, 'split.v')
	os.mkdir_all(dir) or { panic(err) }
	os.write_file(path, source)!
	program := os.join_path(dir, 'program.v')
	os.write_file(program, 'fn main() {\n\tassert answer() == 42\n}\n')!
	// A Windows `clang` usually targets the MSVC ABI, which V cannot build Windows
	// programs with, so use the MinGW gcc there.
	cc := os.find_abs_path_of_executable($if windows { 'gcc' } $else { 'clang' }) or { return }
	ran := os.exec([...coverage_runtime_args(cc), '-no-skip-unused', '-coverage', dir, 'run', dir])
	assert ran.exit_code == 0, ran.output
	line_counters := os.ls(dir)!.filter(it.ends_with('.csv'))
	assert line_counters.len == 1, line_counters.str()
	function_counters := os.ls(dir)!.filter(it.ends_with('.fcount'))
	assert function_counters.len == 1, function_counters.str()
	function_report := os.read_file(os.join_path(dir, function_counters[0]))!
	assert function_report.contains('meta,position,hits\n'), function_report
	function_lines := function_report.split_into_lines().filter(!it.starts_with('#'))
	meta_files := os.ls(os.join_path(dir, 'meta'))!
	assert meta_files.len > 0, meta_files.str()
	mut found_source := false
	for meta_name in meta_files {
		meta := os.read_file(os.join_path(dir, 'meta', meta_name))!
		if meta.contains('split.v') {
			found_source = true
			assert meta.contains('"functions": [{"name": "answer"'), meta
			assert meta.contains('"name": "unused"'), meta
			// Runtime initialization also enters standard-library functions. Only
			// answer from this fixture was called, at position 0 in its metadata.
			source_hash := meta_name.all_before_last('.json')
			source_hits := function_lines.filter(it.starts_with('${source_hash},'))
			assert source_hits == ['${source_hash},0,1'], source_hits.str()
		}
	}
	assert found_source
}

fn test_windows_statistics_and_coverage_clock_avoids_direct_tick_count_import() {
	mut g := FlatGen.new()
	g.emit_windows_monotonic_clock()
	generated := g.sb.str()
	assert generated.contains('ULONGLONG (WINAPI *tick_count_fn)(void)')
	assert generated.contains('GetProcAddress(GetModuleHandleA("kernel32.dll"), "GetTickCount64")')
	assert !generated.contains('GetTickCount64()')
	assert generated.contains('QueryPerformanceCounter(&counter)')
	assert generated.contains('counter.QuadPart / frequency.QuadPart')
	assert generated.contains('counter.QuadPart % frequency.QuadPart')
}

fn test_headerless_coverage_and_profile_write_reports_without_imports() ! {
	// A Windows `clang` usually targets the MSVC ABI, which V cannot build Windows
	// programs with, so use the MinGW gcc there.
	cc := os.find_abs_path_of_executable($if windows { 'gcc' } $else { 'clang' }) or { return }
	root := os.join_path(os.vtmp_dir(), 'v3_instrumented_stdio_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'program.v')
	os.write_file(source, 'fn answer() int { return 6 * 7 }\nfn main() { assert answer() == 42 }\n')!
	compiler := coverage_runtime_args(cc)
	for keep_unused in [false, true] {
		coverage := os.join_path(root, 'coverage_${keep_unused}')
		mut args := [...compiler, '-coverage', coverage]
		if keep_unused {
			args << '-no-skip-unused'
		}
		args << ['run', source]
		ran := os.exec(args)
		assert ran.exit_code == 0, ran.output
		counters := os.ls(coverage)!.filter(it.ends_with('.csv'))
		assert counters.len == 1, counters.str()
		contents := os.read_file(os.join_path(coverage, counters[0]))!
		assert contents.contains('meta,point,hits\n'), contents
		assert contents.split_into_lines().filter(!it.starts_with('#')).len > 1, contents
	}
	profile := os.join_path(root, 'profile.txt')
	ran := os.exec([...compiler, '-profile', profile, 'run', source])
	assert ran.exit_code == 0, ran.output
	report := os.read_file(profile)!
	assert report.contains('main__answer'), report
}

fn test_no_profile_resets_previous_function_instrumentation() {
	mut g := FlatGen.new()
	g.set_profile('-', false, ['main__selected'])
	g.gen_profile_fn_begin('main__selected', 'main', 'selected', false, false)
	assert g.profile_fn_active
	assert g.profile_fn_restore_enabled
	before := g.sb.len
	g.gen_profile_fn_begin('main__ignored', 'main', 'ignored', false, true)
	g.gen_profile_fn_exit()
	assert !g.profile_fn_active
	assert !g.profile_fn_restore_enabled
	assert g.sb.len == before
	g.gen_profile_fn_begin('main__after', 'main', 'after', false, false)
	assert g.profile_fn_active
	assert !g.profile_fn_restore_enabled
	assert g.profile_counters.map(it.fn_name) == ['main__selected', 'main__after']
}

fn test_no_profile_attribute_omits_only_annotated_functions() ! {
	cc := os.find_abs_path_of_executable($if windows { 'gcc' } $else { 'clang' }) or { return }
	root := os.join_path(os.vtmp_dir(), 'no_profile_runtime_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.cp(os.join_path(@VEXEROOT, 'vlib/v/gen/c/testdata/no_profile.vv'), source)!
	for selected in ['', 'main__ignored', 'main__main'] {
		report := os.join_path(root, 'profile.txt')
		mut args := [@VEXE, '-cc', cc, '-gc', 'none', '-nocache', '-no-retry-compilation', '-profile',
			report]
		if selected != '' {
			args << ['-profile-fns', selected]
		}
		args << ['run', source]
		ran := os.exec(args)
		assert ran.exit_code == 0, ran.output
		contents := os.read_file(report)!
		assert !contents.contains('main__ignored'), contents
		assert !contents.contains('ignored_method'), contents
		assert !contents.contains('ignored_generic'), contents
		if selected != 'main__ignored' {
			for name in ['main__main', 'main__observed_child', 'main__observed_after'] {
				line := contents.split_into_lines().filter(it.trim_space().ends_with(name))
				assert line.len == 1, contents
				assert line[0].trim_space().all_before(' ').int() == 1, line.str()
			}
		} else {
			assert !contents.contains('main__observed_child'), contents
			assert !contents.contains('main__observed_after'), contents
		}
	}
	// Explicit returns in excluded functions must not use a preceding function's
	// profiling locals; inspect the actual attribute-to-body codegen path too.
	generated_path := os.join_path(root, 'profile.c')
	generated := os.exec([@VEXE, '-gc', 'none', '-no-retry-compilation', '-profile', '-', '-o',
		generated_path, source])
	assert generated.exit_code == 0, generated.output
	code := os.read_file(generated_path)!
	for symbol in ['ignored(', 'Worker__ignored_method(', 'ignored_generic_T_v_int('] {
		declaration := code.split_into_lines().filter(it.contains(symbol) && it.ends_with(' {'))
		assert declaration.len == 1, declaration.str()
		body := code.all_after(declaration[0]).all_before('\n}')
		assert !body.contains('_PROF_'), body
		assert !body.contains('vpc_'), body
	}
}

fn test_no_trace_omits_entry_but_preserves_callees_and_profiling() ! {
	// A Windows `clang` usually targets the MSVC ABI, which V cannot build Windows
	// programs with, so use the MinGW gcc there.
	cc := os.find_abs_path_of_executable($if windows { 'gcc' } $else { 'clang' }) or { return }
	root := os.join_path(os.vtmp_dir(), 'no_trace_runtime_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	fixture := os.read_file(os.join_path(@VEXEROOT, 'vlib/v/gen/c/testdata/no_profile.vv'))!
	os.write_file(source, fixture.replace('no_profile', 'no_trace'))!
	for selected in ['main.*', 'main.ignored'] {
		report := os.join_path(root, 'profile.txt')
		ran := os.exec([@VEXE, '-cc', cc, '-gc', 'none', '-nocache', '-no-retry-compilation',
			'-trace-calls', '-trace-fns', selected, '-profile', report, 'run', source])
		assert ran.exit_code == 0, ran.output
		assert !ran.output.contains('main.ignored/'), ran.output
		assert !ran.output.contains('ignored_method/'), ran.output
		assert !ran.output.contains('ignored_generic'), ran.output
		if selected == 'main.*' {
			assert ran.output.contains('main.observed_child/0'), ran.output
			assert ran.output.contains('main.observed_after/0'), ran.output
		}
		contents := os.read_file(report)!
		assert contents.contains('main__ignored '), contents
		assert contents.contains('ignored_method'), contents
		assert contents.contains('ignored_generic'), contents
	}
	// Exclusion from profiling alone does not suppress call tracing.
	os.write_file(source, fixture)!
	ran := os.exec([@VEXE, '-cc', cc, '-gc', 'none', '-nocache', '-no-retry-compilation', '-trace-calls',
		'-trace-fns', 'main.*', 'run', source])
	assert ran.exit_code == 0, ran.output
	assert ran.output.contains('main.ignored/0'), ran.output
	assert ran.output.contains('ignored_method/1'), ran.output
	assert ran.output.contains('ignored_generic'), ran.output
}
