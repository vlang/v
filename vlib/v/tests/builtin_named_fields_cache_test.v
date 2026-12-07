import os
import v.cmdexec

fn test_json_builtin_named_fields_from_cached_import() ! {
	$if windows {
		return
	}
	os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'builtin_named_fields_cache_${os.getpid()}')
	modules := os.join_path(root, 'modules')
	module_dir := os.join_path(modules, 'namedfields')
	os.mkdir_all(module_dir)!
	cache := os.join_path(root, 'cache')
	defer { os.rmdir_all(root) or {} }
	// Select cache use explicitly; a parent test runner may pass -nocache in VFLAGS.
	environment := {
		'VFLAGS':                              ''
		'VOSARGS':                             ''
		'V3_CACHE_FORCE_SOURCE':               ''
		'V3_CACHE_TRACE':                      '1'
		'V3CACHE':                             cache
		'VTMP':                                cache
		'VMODULES':                            modules
		'V3_CACHE_DISABLE_INCREMENTAL':        '1'
		'V3_CACHE_DISABLE_PROGRAM_EXECUTABLE': '1'
	}
	os.write_file(os.join_path(module_dir, 'namedfields.v'), 'module namedfields
pub struct Fields {
pub:
	i64 i64 @[json: "number"]
	string string
	bool bool
}
pub fn value() Fields { return Fields{ i64: 42, string: "text", bool: true } }
pub struct Embedded {
	Fields
pub:
	extra string
}
')!
	source := os.join_path(root, 'main.v')
	program := 'import json2
import namedfields
import os
fn main() {
	assert os.getpid() > 0
	value := namedfields.value()
	println(json2.encode(value))
	println(json2.encode(namedfields.Embedded{ Fields: value, extra: "more" }))
	\$for field in namedfields.Fields.fields { assert !field.is_embed }
}
'
	// The warm build also checks os's implicit closure runtime after an entry edit.
	warm_program := program.replace('os.getpid() > 0', 'positive(os.getpid())') +
		'\nfn positive(n int) bool { return n > 0 }\n'
	expected := '{"number":42,"string":"text","bool":true}\n' +
		'{"number":42,"string":"text","bool":true,"extra":"more"}'
	output := os.join_path(root, 'program')
	mut compiler_args := ['-memory-limit', '2048M', '-gc', 'none', '-cc', 'cc', '-show-timings']
	$if linux {
		job := os.getenv('GITHUB_JOB')
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if job == 'sanitize-memory-clang' || asan_glibc {
			compiler_args << ['-d', 'glibc']
		}
		if job in ['sanitize-memory-clang', 'sanitize-address-clang-without-gc'] {
			// These JSON cache builds do not exercise signal handling.
			compiler_args << ['-d', 'no_segfault_handler']
		}
	}
	for mode in ['uncached', 'cold', 'warm'] {
		os.write_file(source, if mode == 'warm' { warm_program } else { program })!
		mut args := compiler_args.clone()
		if mode == 'uncached' { args << '-nocache' }
		args << ['-o', output, source]
		build := cmdexec.run_in_merged_with_env(@VEXE, args, '', environment)
		assert build.exit_code == 0, '${mode}: ${build.output}'
		parsed := build.output.all_after_last('parsed .v files').trim_space().all_before(' ').int()
		if mode == 'cold' {
			assert parsed > 1, build.output
			assert build.output.contains('Caching module namedfields...'), build.output
			assert os.walk_ext(cache, '.vh').any(os.file_name(it).starts_with('namedfields_'))
		} else if mode == 'warm' {
			assert !build.output.contains('Caching module '), build.output
			assert !build.output.contains('V3 module cache miss'), build.output
			assert !build.output.contains('V3 module cache object miss'), build.output
			assert !build.output.contains('V3 module cache dependency miss'), build.output
			assert !build.output.contains('V3 module cache fallback'), build.output
			// Only the entry should be parsed from source; imports must use cached headers.
			assert parsed == 1, build.output
		}
		run := cmdexec.run_in_merged_with_env(output, [], '', environment)
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == expected, '${mode}: ${run.output}'
	}
}
