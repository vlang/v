module fastc

import os
import time
import v.cmdexec
import v.pref

const fastc_tuple_runtime_root = os.join_path(os.vtmp_dir(),
	'fastc_tuple_runtime_${os.getpid()}_${time.now().unix_nano()}')

const fastc_native_tuple_source = $embed_file('testdata/tuple_abi/native_tuple.vv').to_string()

const fastc_integer_tuple_source = $embed_file('testdata/tuple_abi/integer_tuple.vv').to_string()

fn testsuite_end() {
	os.rmdir_all(fastc_tuple_runtime_root) or {}
}

fn write_fastc_native_tuple_files(root string) ! {
	os.mkdir_all(os.join_path(root, 'callbacks'))!
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'native_tuple_abi' }")!
	os.write_file(os.join_path(root, 'native.h'), $embed_file('testdata/tuple_abi/native.h').to_string())!
	os.write_file(os.join_path(root, 'callbacks', 'callbacks.v'),
		$embed_file('testdata/tuple_abi/callbacks.vv').to_string())!
}

fn run_fastc_tuple_c_baseline(root string, source string) ! {
	os.mkdir_all(root)!
	source_path := os.join_path(root, 'main.v')
	os.write_file(source_path, source)!
	baseline := os.join_path(root, 'baseline')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'c', '-gc', 'none', '-o', baseline,
		source_path], @VEXEROOT, {
		'VEXE':    @VEXE
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(baseline, [])
	assert run.exit_code == 0, run.output
}

fn fastc_tuple_runtime_prefs(target_headers bool) &pref.Preferences {
	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	prefs.building_v = true
	prefs.target = pref.host_target()
	prefs.backend = 'fastc'
	prefs.ccompiler = 'clang'
	prefs.target_libc_headers = target_headers
	prefs.user_defines = ['gc_none', 'no_backtrace', 'v3_backend']
	return prefs
}

fn fastc_tuple_pattern_flags() ![]string {
	root := fastc_tuple_runtime_root
	result := os.join_path(root, 'pattern-supported')
	if !os.is_file(result) {
		os.mkdir_all(root)!
		probe_source := os.join_path(root, 'pattern_probe.c')
		probe_object := os.join_path(root, 'pattern_probe.o')
		os.write_file(probe_source, 'int main(void) { return 0; }\n')!
		probe := cmdexec.run('cc', ['-Werror', '-ftrivial-auto-var-init=pattern', '-c', probe_source,
			'-o', probe_object])
		os.write_file(result, (probe.exit_code == 0).str())!
	}
	if os.read_file(result)! == 'true' {
		// Expose unwritten upper bytes when the compiler supports stack-pattern initialization.
		return ['-ftrivial-auto-var-init=pattern']
	}
	return []string{}
}

fn fastc_tuple_runtime_program(target_headers bool) !string {
	root := os.join_path(fastc_tuple_runtime_root, 'headers_${target_headers}')
	program := os.join_path(root, 'program')
	if os.is_executable(program) {
		return program
	}
	os.mkdir_all(root)!
	if target_headers {
		write_fastc_native_tuple_files(root)!
		os.mkdir_all(os.join_path(root, 'integer_tuples'))!
		os.write_file(os.join_path(root, 'integer_tuples', 'probe.v'),
			fastc_integer_tuple_source.replace_once('module main', 'module integer_tuples')
				.replace_once('fn main() {', 'pub fn exercise() {'))!
		main := fastc_native_tuple_source.replace_once('import callbacks', 'import callbacks\nimport integer_tuples')
			.replace_once('fn main() {', 'fn check_native_tuple() {') + '
fn C.getenv(&char) &char

fn main() {
	selected := unsafe { C.getenv(c"FASTC_TUPLE_CASE") }
	if selected == unsafe { nil } { panic("missing FastC tuple case") }
	match unsafe { cstring_to_vstring(selected) } {
		"native_tuple" { check_native_tuple() }
		"integer_tuple" { integer_tuples.exercise() }
		"all_cases" {
			integer_tuples.exercise()
			println("integer_tuple")
			check_native_tuple()
			println("native_tuple")
		}
		else { panic("unknown FastC tuple case") }
	}
}
'
		os.write_file(os.join_path(root, 'main.v'), main)!
	} else {
		os.write_file(os.join_path(root, 'main.v'), fastc_integer_tuple_source)!
	}
	generated := os.join_path(root, 'main.c')
	os.write_file(generated, generate_files([root], fastc_tuple_runtime_prefs(target_headers))!)!
	pattern_flags := fastc_tuple_pattern_flags()!
	build := cmdexec.run('cc', ['-std=gnu11', '-O2', '-pthread', ...pattern_flags, '-o', program,
		generated])
	assert build.exit_code == 0, build.output
	return program
}

fn run_fastc_tuple_case(name string, target_headers bool) ! {
	program := fastc_tuple_runtime_program(target_headers)!
	batch := target_headers && os.getenv('VTEST_ONLY_FN') == ''
	completion := '${program}.passed'
	if batch && os.is_file(completion) {
		return
	}
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		'FASTC_TUPLE_CASE': if batch { 'all_cases' } else { name }
	})
	assert run.exit_code == 0, '${name}, target headers ${target_headers}: ${run.output}'
	if batch {
		assert run.output.split_into_lines() == ['integer_tuple', 'native_tuple'], run.output
		os.write_file(completion, '')!
	}
}

fn test_fastc_integer_tuple_components_use_declared_storage_width() ! {
	$if macos || linux {
		run_fastc_tuple_c_baseline(os.join_path(fastc_tuple_runtime_root, 'integer_baseline'),
			fastc_integer_tuple_source)!
		for target_headers in [false, true] {
			run_fastc_tuple_case('integer_tuple', target_headers)!
		}
	}
}

fn test_fastc_native_tuple_function_pointers_preserve_register_returns() ! {
	$if macos || linux {
		root := os.join_path(fastc_tuple_runtime_root, 'native_baseline')
		write_fastc_native_tuple_files(root)!
		run_fastc_tuple_c_baseline(root, fastc_native_tuple_source)!
		hosted := generate_files([root], fastc_tuple_runtime_prefs(false))!
		assert !hosted.contains('v_fastc_native_pair_u64'), hosted
		run_fastc_tuple_case('native_tuple', true)!
	}
}
