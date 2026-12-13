import os

fn test_freestanding_real_path_matches_hosted_filesystem_resolution() ! {
	$if !(linux || macos) || !(amd64 || arm64) {
		return
	}
	arch := $if amd64 { 'amd64' } $else { 'arm64' }
	root := os.join_path(os.vtmp_dir(), 'freestanding_realpath_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'real', 'inner'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'real', 'inner', 'entry.scm'), 'datum')!
	os.write_file(os.join_path(root, 'real', 'outer'), 'outer')!
	os.symlink('.', os.join_path(root, 'again'))!
	os.symlink('real/inner', os.join_path(root, 'relative'))!
	os.symlink(os.join_path(root, 'real', 'inner'), os.join_path(root, 'absolute'))!
	os.symlink('missing', os.join_path(root, 'dangling'))!
	os.symlink('cycle', os.join_path(root, 'cycle'))!
	os.symlink('growing/..', os.join_path(root, 'growing'))!
	os.symlink('right', os.join_path(root, 'left'))!
	os.symlink('left', os.join_path(root, 'right'))!
	long_target := './'.repeat(300) + 'real/inner'
	os.symlink(long_target, os.join_path(root, 'long_target'))!
	for i in 0 .. 42 {
		target := if i == 41 { 'real/inner' } else { 'chain${i + 1}' }
		os.symlink(target, os.join_path(root, 'chain${i}'))!
	}
	// Concatenate raw spellings deliberately: join_path normalizes the very
	// dot, slash and symlink-order cases this test must preserve.
	mut paths := [
		root + '/real/inner/entry.scm',
		root + '/again/again/real/inner/entry.scm',
		root + '/relative/../outer',
		root + '/absolute/./entry.scm',
		root + '/relative//../inner/',
		root + '/long_target/entry.scm',
		root + '/long_target/' + './'.repeat(300) + 'entry.scm',
		root + '/real/' + './'.repeat(2100) + 'inner/entry.scm',
		root + '/chain41/entry.scm',
		root + '/chain11/entry.scm',
		root + '/chain10/entry.scm',
		root + '/chain9/entry.scm',
		root + '/chain8/entry.scm',
		root + '/chain2/entry.scm',
		root + '/chain1/entry.scm',
		root + '/chain0/entry.scm',
		root + '/dangling',
		root + '/dangling/../real',
		root + '/cycle',
		root + '/growing',
		root + '/left',
		root + '/cycle/..',
		root + '/real/inner/entry.scm/',
		root + '/real/inner/entry.scm/.',
		root + '/real/inner/entry.scm/..',
		root + '/missing/../real',
		root + '/' + 'x'.repeat(256),
		root + '/' + 'x'.repeat(4096),
		root + '/real/inner/../../../../../../../../..',
		'.',
		'..',
		'/',
		'////',
		'',
		(os.path_rel(os.getwd(), root)!) + '/relative/../outer',
	]
	// Darwin's initial spelling and expanded pending suffix have distinct bounds.
	// The hosted oracle also preserves Linux's acceptance of these long spellings.
	relative := (os.path_rel(os.getwd(), root)!) + '/real/inner/entry.scm'
	for limit in [1023, 1024, 1025] {
		suffix := 'real/inner/entry.scm'
		paths << root + '/'.repeat(limit - root.len - suffix.len) + suffix
		relative_padding := limit - relative.len
		paths << './'.repeat(relative_padding / 2) +
			(if relative_padding % 2 == 1 { '/' } else { '' }) + relative
		paths << '/'.repeat(limit)
		padding := limit - long_target.len - 1 - 'entry.scm'.len
		paths << root + '/long_target/' + './'.repeat(padding / 2) +
			(if padding % 2 == 1 { '/' } else { '' }) + 'entry.scm'
	}
	mut arguments := []string{}
	for path in paths { arguments << [path, os.real_path(path)] }
	source := os.join_path(@VEXEROOT, 'vlib/os/testdata/freestanding_realpath/main.c.v')
	for optimized in [false, true] {
		for mode in ['hosted', 'bare', 'syscalls', 'autofree'] {
			binary := os.join_path(root, '${mode}_${optimized}')
			mut command := [@VEXE, '-no-retry-compilation', '-gc', 'none', '-cc', 'clang', '-arch',
				arch]
			if optimized { command << '-prod' }
			if mode in ['bare', 'autofree'] { command << '-freestanding' }
			if mode == 'autofree' { command << '-autofree' }
			if mode == 'syscalls' {
				command << '-syscalls'
				$if linux {
					command << ['-d', 'realpath_track_alloc', '-cflags', '-DREALPATH_TRACK_ALLOC',
						'-ldflags', '-Wl,--wrap=malloc,--wrap=calloc,--wrap=realloc,--wrap=free']
				}
			}
			command << ['-o', binary, source]
			built := os.exec(command)
			assert built.exit_code == 0, '${mode}: ${built.output}'
			ran := os.exec([binary, ...arguments])
			assert ran.exit_code == 0, '${mode}: ${ran.output}'
			assert ran.output.trim_space() == 'freestanding real_path passed', ran.output
		}
	}
}

fn test_raw_profile_report_v_policy_with_host_descriptors() ! {
	$if !amd64 || windows {
		return
	}
	cc := os.find_abs_path_of_executable('clang') or { return }
	work := os.join_path(os.vtmp_dir(), 'profile_v_report_${os.getpid()}')
	os.mkdir_all(work)!
	defer { os.rmdir_all(work) or {} }
	// Exercise the actual V report policy on hosted descriptors. Target-only
	// inclusion is checked separately with unmodified cross-target generation.
	source := os.read_file(os.join_path(@VEXEROOT, 'vlib/v/profile/report_d_freestanding.v'))!
	assert source.contains('$if macos && amd64 && !native {')
	os.write_file(os.join_path(work, 'report.v'), source.replace_once('module profile', 'module main').replace_once('$if macos && amd64 && !native {', '$if amd64 {'))!
	fixtures := os.join_path(@VEXEROOT, 'vlib/v/compiler_tests/testdata/profile_report')
	for name in ['main.c.v', 'format_oracle.c', 'format_oracle.h'] {
		os.cp(os.join_path(fixtures, name), os.join_path(work, name))!
	}
	for prod in [false, true] {
		binary := os.join_path(work, 'report')
		mut command := [@VEXE, '-no-retry-compilation', '-gc', 'none', '-cc', cc, '-o', binary,
			work]
		if prod { command << '-prod' }
		built := os.exec(command)
		assert built.exit_code == 0, built.output
		ran := os.exec([binary, os.join_path(work, 'report.txt')])
		assert ran.exit_code == 0, ran.output
		assert ran.output.contains(' main__stdout \n'), ran.output
		assert ran.output.trim_space().ends_with('V profile report writer passed'), ran.output
	}
}

fn profile_report_function_body(source string, name string) string {
	definitions := source.split_into_lines().filter(it.contains(' ${name}(') && it.ends_with(' {'))
	assert definitions.len == 1, '${name}: ${definitions}'
	return source.all_after(definitions[0]).all_before('\n}\n')
}

fn compile_profile_report_fragment(source string, runtime string, work string, prod bool) ! {
	clang := os.find_abs_path_of_executable('clang') or { return }
	start := source.index('// V profile counters:') or { panic('profile counters missing') }
	function := 'void vprint_profile_stats(void) {'
	end := source.index(function) or { panic('profile report missing') }
	support := source[start..end] + function + profile_report_function_body(source, 'vprint_profile_stats') + '\n}\n'
	// Keep the actual generated prototypes on the same side of the report body.
	// This must fail C compilation when generation puts a helper call first.
	mut before := ''
	mut after := ''
	for name in ['begin_report', 'write_report_row', 'end_report'] {
		declarations := source.split_into_lines().filter(!it.starts_with('\t') && it.contains(' ${runtime}__${name}(') && it.ends_with(';'))
		assert declarations.len == 1, '${name}: ${declarations}'
		declaration := declarations[0]
		position := source.index(declaration) or { panic(declaration) }
		if position < start { before += declaration + '\n' } else { after += declaration + '\n' }
	}
	rows := profile_report_function_body(source, 'vprint_profile_stats').split_into_lines().filter(it.contains('if (') && it.contains('__write_report_row('))
	assert rows.len > 0
	calls := rows[0].all_after('if (').all_before(')')
	counter := calls.all_before_last('_calls')
	traced := support.contains('_v_profile_previous_trace')
	// The fragment uses the preamble's portability macros; carry over their exact definitions.
	mut macros := ''
	for macro in ['V_NULL', 'V_THREAD_LOCAL'] {
		marker := '#if !defined(${macro})\n'
		macro_start := source.index(marker) or { continue }
		macro_end := source.index_after('\n#endif\n#endif\n', macro_start) or {
			panic('${macro} definition is not terminated')
		}
		macros += source[macro_start..macro_end + '\n#endif\n#endif\n'.len]
	}
	fixture := '#include <assert.h>
#include <stdbool.h>
#include <stdint.h>
${macros}
typedef uint8_t u8;
typedef uint64_t u64;
typedef struct { u8* str; int64_t len; int is_lit; } string;
typedef struct { int open; } ${runtime}__Report;
bool trace_calls__g_trace_in_hook;
static int opened, written, closed;
${before}
${support}
${after}
${runtime}__Report ${runtime}__begin_report(string path) {
 assert(path.len > 0 && path.str != 0);
 assert(trace_calls__g_trace_in_hook == ${if traced { 'true' } else { 'false' }});
 opened++;
 return (${runtime}__Report){1};
}
void ${runtime}__write_report_row(${runtime}__Report* report, u64 calls, double total, double own, string name) {
 assert(report->open && calls == 3 && total == 9 && own == 6);
 assert(name.len > 0 && name.str != 0);
 written++;
}
void ${runtime}__end_report(${runtime}__Report* report) {
 assert(report->open);
 report->open = 0;
 closed++;
}
int main(void) {
 (void)prof_measured_time;
 ${calls} = 3;
 ${counter} = 9;
 ${counter}_only_current = 6;
 vprint_profile_stats();
 assert(opened == 1 && written == 1 && closed == 1);
 assert(!trace_calls__g_trace_in_hook);
 return 0;
}
'
	c_source := os.join_path(work, 'profile_fragment.c')
	binary := os.join_path(work, 'profile_fragment')
	os.write_file(c_source, fixture)!
	compiled := os.exec([clang, '-std=c11', '-Wall', '-Wextra', '-Werror',
		if prod { '-O2' } else { '-O0' }, c_source, '-o', binary])
	assert compiled.exit_code == 0, compiled.output
	ran := os.exec([binary])
	assert ran.exit_code == 0, ran.output
}

fn test_raw_profile_and_trace_generation_keeps_hosted_and_arm64_paths() ! {
	work := os.join_path(os.vtmp_dir(), 'profile_report_codegen_${os.getpid()}')
	os.mkdir_all(work)!
	defer { os.rmdir_all(work) or {} }
	source := os.join_path(work, 'main.v')
	os.write_file(source, "fn main() { println('profile report candidate') }\n")!
	for prod in [false, true] {
		for target in ['raw', 'raw_trace', 'hosted', 'arm64'] {
			output := os.join_path(work, 'report.c')
			mut command := [@VEXE, '-no-retry-compilation', '-gc', 'none', '-cc', 'clang', '-os',
				'macos', '-arch', if target == 'arm64' { 'arm64' } else { 'amd64' }, '-profile',
				os.join_path(work, 'profile "report".txt'), '-o', output]
			if prod { command << '-prod' }
			if target != 'hosted' { command << '-freestanding' }
			if target == 'raw_trace' { command << '-trace-calls' }
			command << source
			built := os.exec(command)
			assert built.exit_code == 0, built.output
			code := os.read_file(output)!
			report := profile_report_function_body(code, 'vprint_profile_stats')
			if target.starts_with('raw') {
				compile_profile_report_fragment(code, 'profile', work, prod)!
				assert report.contains('profile__begin_report('), report
				assert report.contains('profile__write_report_row('), report
				assert report.contains('profile__end_report('), report
				for symbol in ['fopen(', 'fprintf(', 'printf(', 'fclose(', 'FILE*'] {
					assert !report.contains(symbol), report
				}
				for name in ['begin_report', 'write_report_row', 'append_report_float', 'end_report'] {
					body := profile_report_function_body(code, 'profile__${name}')
					assert !body.contains('_PROF_') && !body.contains('trace_calls__on_call('), body
				}
				if target == 'raw_trace' {
					for name in ['on_call', 'initialize_trace_clock_and_header'] {
						body := profile_report_function_body(code, 'trace_calls__${name}')
						assert !body.contains('fprintf(') && !body.contains('fflush('), body
						assert body.contains(if name == 'on_call' {
							'write_raw_trace_row('
						} else {
							'eprintln('
						}), body
					}
					assert report.contains('g_trace_in_hook = true;'), report
					assert report.contains('g_trace_in_hook = _v_profile_previous_trace;'), report
				}
			} else {
				assert !report.contains('profile__begin_report('), report
				assert report.contains('fopen(') && report.contains('fprintf(') && report.contains('fclose('), report
			}
			// Reporting still registers both signal callbacks and normal-exit output.
			assert code.contains('v_signal_with_handler_cast(SIGINT,'), target
			assert code.contains('v_signal_with_handler_cast(SIGTERM,'), target
			assert code.contains('atexit(vprint_profile_stats);'), target
		}
	}
}

fn test_raw_profile_runtime_remains_distinct_from_user_profile_module() ! {
	work := os.join_path(os.vtmp_dir(), 'profile_report_namespace_${os.getpid()}')
	os.mkdir_all(os.join_path(work, 'profile'))!
	defer { os.rmdir_all(work) or {} }
	os.write_file(os.join_path(work, 'v.mod'), "Module { name: 'report_namespace' }\n")!
	os.write_file(os.join_path(work, 'profile/profile.v'), 'module profile\npub fn sample() int { return 7 }\n')!
	source := os.join_path(work, 'main.v')
	os.write_file(source, 'import profile\nfn main() { assert profile.sample() == 7 }\n')!
	output := os.join_path(work, 'report.c')
	built := os.exec([@VEXE, '-no-retry-compilation', '-gc', 'none', '-cc', 'clang', '-os', 'macos',
		'-arch', 'amd64', '-freestanding', '-profile', '-', '-o', output, source])
	assert built.exit_code == 0, built.output
	code := os.read_file(output)!
	report := profile_report_function_body(code, 'vprint_profile_stats')
	assert report.contains('v__profile__Report _v_profile_report'), report
	for name in ['begin_report', 'write_report_row', 'end_report'] {
		assert report.contains('v__profile__${name}('), report
		assert profile_report_function_body(code, 'v__profile__${name}').len > 0, name
	}
	compile_profile_report_fragment(code, 'v__profile', work, false)!
}

fn test_raw_trace_hooks_do_not_enter_allocator_or_free_stack_views() ! {
	$if !linux || !amd64 {
		return
	}
	clang := os.find_abs_path_of_executable('clang') or { return }
	work := os.join_path(os.vtmp_dir(), 'raw_trace_no_alloc_${os.getpid()}')
	os.mkdir_all(work)!
	defer { os.rmdir_all(work) or {} }
	// Reuse the target V implementation with only target selection and its
	// output sink replaced. The independent C sink rejects allocator reentry.
	for name in ['tracing_calls.c.v', 'tracing_calls_nix.c.v', 'tracing_calls_raw_d_freestanding.v'] {
		original := os.read_file(os.join_path(@VEXEROOT, 'vlib/v/trace_calls', name))!
		policy := original.replace_once('module trace_calls', 'module main')
			.replace('$if freestanding && macos && amd64 && !native {', '$if amd64 {')
			.replace('$if !(freestanding && macos && amd64 && !native) {', '$if !amd64 {')
			.replace('$if macos && amd64 && !native {', '$if amd64 {')
			.replace('eprint(', 'test_eprint(').replace('eprintln(', 'test_eprintln(')
		os.write_file(os.join_path(work, name.replace('_d_freestanding', '')), policy)!
	}
	fixture := os.join_path(@VEXEROOT, 'vlib/v/compiler_tests/testdata/raw_trace')
	for name in ['main.c.v', 'guard.c', 'guard.h'] {
		os.cp(os.join_path(fixture, name), os.join_path(work, name))!
	}
	for role in ['debug', 'prod', 'autofree'] {
		binary := os.join_path(work, 'trace')
		mut command := [@VEXE, '-no-retry-compilation', '-gc', 'none', '-cc', clang, '-ldflags',
			'-Wl,--wrap=malloc,--wrap=calloc,--wrap=realloc,--wrap=free', '-o', binary]
		if role == 'prod' { command << '-prod' }
		if role == 'autofree' { command << '-autofree' }
		command << work
		built := os.exec(command)
		assert built.exit_code == 0, '${role}: ${built.output}'
		ran := os.exec([binary])
		assert ran.exit_code == 0, '${role}: ${ran.output}'
		assert ran.output.trim_space() == 'allocation-free raw tracing passed', ran.output
	}
}
