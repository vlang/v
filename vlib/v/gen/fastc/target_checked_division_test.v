module fastc

import os
import time
import v.cmdexec
import v.pref

const vinix_runtime_root = os.join_path(os.vtmp_dir(),
	'fastc_vinix_runtime_${os.getpid()}_${time.now().unix_nano()}')

const vinix_success_marker = '__fastc_vinix_runtime_case__'

fn testsuite_end() {
	os.rmdir_all(vinix_runtime_root) or {}
}

const vinix_interface_receiver_source = $embed_file('testdata/oracle_interface_receiver.vv').to_string()

fn vinix_runtime_prefs(target_headers bool) &pref.Preferences {
	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	prefs.building_v = true
	prefs.backend = 'fastc'
	prefs.ccompiler = 'clang'
	prefs.user_defines = ['gc_none', 'no_backtrace', 'v3_backend']
	if target_headers {
		prefs.target_libc_headers = true
		prefs.target = pref.target_from('vinix', pref.host_arch()) or { panic(err) }
		prefs.exclude = ['@vlib/builtin/backtraces_nix.c.v']
		prefs.user_defines << 'fastc_interface_width'
	}
	return prefs
}

fn vinix_runtime_program(target_headers bool) !string {
	root := os.join_path(vinix_runtime_root, if target_headers { 'target' } else { 'hosted' })
	program := os.join_path(root, 'program')
	if os.is_executable(program) {
		return program
	}
	os.mkdir_all(root)!
	mut flags := ['-std=gnu11', '-pthread', '-O2', '-fno-strict-aliasing',
		'-Werror=incompatible-pointer-types']
	if target_headers {
		os.mkdir_all(os.join_path(root, 'sizing'))!
		os.write_file(os.join_path(root, 'sizing', 'sizing.v'), 'module sizing\npub const width = 3\n')!
		os.mkdir_all(os.join_path(root, 'atomics'))!
		os.write_file(os.join_path(root, 'atomics', 'atomic_host.h'),
			$embed_file('testdata/oracle_atomic_host.h').to_string())!
		os.write_file(os.join_path(root, 'atomics', 'atomics.c.v'),
			$embed_file('testdata/oracle_atomics.vv').to_string())!
		fixtures := {
			'integer_division':         $embed_file('testdata/target_integer_division.vv').to_string()
			'translated_division':      $embed_file('testdata/oracle_checked_division.vv').to_string()
			'transparent_generic':      $embed_file('testdata/oracle_transparent_generic.vv').to_string()
			'compound_dimensions':      $embed_file('testdata/oracle_compound_dimensions.vv').to_string()
			'indexed_callback':         $embed_file('testdata/oracle_indexed_callback.vv').to_string().replace('next_index()', 'next_callback_index()')
			'generic_interface_fields': $embed_file('testdata/oracle_generic_interface_fields.vv').to_string()
			'interface_receiver':       vinix_interface_receiver_source
		}
		mut branches := []string{cap: fixtures.len}
		for name, fixture in fixtures {
			probe := fixture.replace_once('fn main() {', 'fn check_${name}() {')
				.replace_once('fn C.getenv(&char) &char\n', '')
			os.write_file(os.join_path(root, '${name}.c.v'), probe)!
			branches << '"${name}" { check_${name}() }'
		}
		// Each case uses local state or its own globals. Division errors still run separately.
		mut success_calls := []string{cap: fixtures.len}
		for name in fixtures.keys() {
			success_calls << 'println("${vinix_success_marker}${name}")\ncheck_${name}()'
		}
		branches << '"successful_cases" {
${success_calls.join('\n')}
println("${vinix_success_marker}end")
}'
		os.write_file(os.join_path(root, 'main.c.v'), 'module main

fn C.getenv(&char) &char

fn main() {
	selected := unsafe { C.getenv(c"FASTC_VINIX_RUNTIME_CASE") }
	if selected == unsafe { nil } { panic("missing Vinix test case") }
	match unsafe { cstring_to_vstring(selected) } {
		${branches.join('\n')}
		else { panic("unknown Vinix test case") }
	}
}
')!
		flags << '-D__vinix__'
	} else {
		os.write_file(os.join_path(root, 'main.v'), vinix_interface_receiver_source)!
	}
	mut generated := generate_files([root], vinix_runtime_prefs(target_headers))!
	if target_headers {
		generated += '\n_Static_assert(__builtin_types_compatible_p(NativePointer, int *), "native pointer width");\n_Static_assert(__builtin_types_compatible_p(NativeDoublePointer, int **), "native double pointer width");\n'
	}
	c_path := os.join_path(root, 'main.c')
	os.write_file(c_path, generated)!
	build := cmdexec.run('cc', [...flags, '-o', program, c_path])
	assert build.exit_code == 0, build.output
	return program
}

fn vinix_runtime_c() string {
	program := vinix_runtime_program(true) or { panic(err) }
	return os.read_file(os.join_path(os.dir(program), 'main.c')) or { panic(err) }
}

fn run_vinix_runtime_case(name string, env map[string]string) os.Result {
	program := vinix_runtime_program(true) or { panic(err) }
	mut case_env := env.clone()
	case_env['FASTC_VINIX_RUNTIME_CASE'] = name
	return cmdexec.run_in_merged_with_env(program, [], os.dir(program), case_env)
}

fn vinix_runtime_success_output(name string) !string {
	env := {
		'FASTC_INT_DIVISION_MODE': ''
		'FASTC_DIVISION_MODE':     ''
	}
	if os.getenv('VTEST_ONLY_FN') != '' {
		run := run_vinix_runtime_case(name, env)
		assert run.exit_code == 0, run.output
		return run.output
	}
	output_path := os.join_path(vinix_runtime_root, 'successful_cases.out')
	output := if os.is_file(output_path) {
		os.read_file(output_path)!
	} else {
		run := run_vinix_runtime_case('successful_cases', env)
		assert run.exit_code == 0, run.output
		assert run.output.starts_with(vinix_success_marker), run.output
		assert run.output.ends_with('${vinix_success_marker}end\n'), run.output
		os.write_file(output_path, run.output)!
		run.output
	}
	marker := '${vinix_success_marker}${name}\n'
	begin := output.index(marker) or { return error('missing output for ${name}: ${output}') }
	start := begin + marker.len
	end := output.index_after(vinix_success_marker, start) or {
		return error('missing end of output for ${name}: ${output}')
	}
	return output[start..end]
}

fn test_fastc_mutable_interface_dispatches_value_and_pointer_receivers() ! {
	$if macos || linux {
		for target_headers in [false, true] {
			program := vinix_runtime_program(target_headers)!
			generated := os.read_file(os.join_path(os.dir(program), 'main.c'))!
			assert generated.contains('ValueFactory_instantiate(*(ValueFactory *)value._object,arg1)'), generated
			assert generated.contains('PointerFactory_instantiate((PointerFactory *)value._object,arg1)'), generated
			output := if target_headers {
				vinix_runtime_success_output('interface_receiver')!
			} else {
				run := cmdexec.run(program, [])
				assert run.exit_code == 0, run.output
				run.output
			}
			assert output == 'interface receiver ABI works\n', output
		}
	}
}

@[unsafe]
fn test_fastc_checked_division_preserves_platform_int_width() {
	$if macos || linux {
		output := vinix_runtime_success_output('integer_division')!
		assert output == 'platform int division works\n', output
		for mode, message in {
			'd': 'division by zero'
			'm': 'modulo by zero'
			'o': 'integer overflow'
			'r': 'integer overflow'
			'n': 'integer overflow'
			'a': 'integer overflow'
			'b': 'integer overflow'
		} {
			failed := run_vinix_runtime_case('integer_division', {
				'FASTC_INT_DIVISION_MODE': mode
			})
			assert failed.exit_code != 0, '${mode}: ${failed.output}'
			assert failed.output.contains(message), '${mode}: ${failed.output}'
		}
	}
}

@[unsafe]
fn test_fastc_translated_target_checked_division_matches_ordinary_c() {
	$if macos || linux {
		c_source := vinix_runtime_c()
		assert c_source.contains('division by zero')
		assert c_source.contains('modulo by zero')
		assert c_source.contains('__vf_div_target')
		output := vinix_runtime_success_output('translated_division')!
		assert output == 'checked target division works\n', output
		for mode, message in {
			'd': 'division by zero'
			'm': 'modulo by zero'
			't': 'division by zero'
			'p': 'division by zero'
			'q': 'modulo by zero'
			's': 'integer overflow'
			'l': 'integer overflow'
			'b': 'division by zero'
			'n': 'modulo by zero'
			'a': 'division by zero'
		} {
			failed := run_vinix_runtime_case('translated_division', {
				'FASTC_DIVISION_MODE': mode
			})
			assert failed.exit_code != 0, '${mode}: ${failed.output}'
			assert failed.output.contains(message), '${mode}: ${failed.output}'
		}
	}
}

fn test_fastc_generic_arguments_inside_unsafe_blocks_keep_indexed_global_types() {
	$if macos || linux {
		c_source := vinix_runtime_c()
		assert c_source.contains('load_mono_u64(')
		assert !c_source.contains('load_mono_voidptr(')
		output := vinix_runtime_success_output('transparent_generic')!
		assert output == 'transparent generic arguments work\n', output
	}
}

fn test_fastc_compound_fixed_array_dimensions_preserve_native_layout() {
	$if macos || linux {
		c_source := vinix_runtime_c()
		assert c_source.contains('FixedArray_EXPRHEX')
		// A nested default struct must be a braced static initializer, not a C compound literal.
		assert c_source.contains('.key_values={.all_deleted=')
		assert !c_source.contains('FixedArray_(')
		output := vinix_runtime_success_output('compound_dimensions')!
		assert output == 'compound dimensions work\n', output
	}
}

fn test_fastc_indexed_callbacks_preserve_signatures_payloads_and_index_evaluation() {
	$if macos || linux {
		c_source := vinix_runtime_c()
		assert c_source.contains('u64 (*)(u64)')
		assert c_source.contains('Option (*)(u64)')
		assert c_source.contains('__v_result (*)(u64)')
		output := vinix_runtime_success_output('indexed_callback')!
		assert output == 'indexed callbacks work\n', output
	}
}

fn test_fastc_generic_mutable_interface_fields_retain_concrete_types() {
	$if macos || linux {
		c_source := vinix_runtime_c()
		assert c_source.contains('atomics__inc_mono_int(')
		assert c_source.contains('atomics__inc_mono_u64(')
		assert c_source.contains('atomics__cas_mono_int(')
		output := vinix_runtime_success_output('generic_interface_fields')!
		assert output == 'generic interface atomics work\n', output
	}
}
