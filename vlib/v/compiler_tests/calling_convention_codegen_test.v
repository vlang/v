import os
import v.tempname

fn calling_convention_typedef_name(code string, convention string) string {
	prefix := if convention == '' {
		'typedef u32 (*'
	} else {
		'typedef u32 (VCALLCONV(${convention}) *'
	}
	lines := code.split_into_lines().filter(it.starts_with(prefix) && it.ends_with(')(u32);'))
	assert lines.len == 1, lines.str()
	return lines[0].all_after(prefix).all_before(')')
}

fn test_calling_conventions_reach_callback_types_and_function_declarators() {
	root := os.join_path(os.vtmp_dir(), 'calling_convention_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	fixture := os.join_path(@VEXEROOT, 'vlib/v/compiler_tests/testdata/calling_conventions.vv')
	output := os.join_path(root, 'callbacks.c')
	// The C externs need only prototypes in this fixture. Run its V callbacks
	// separately, so the executable does not require a foreign object to link.
	mut source := os.read_file(fixture)!
	for call in ['inferred_external := C.std_external', 'inferred_external(1)', 'C.std_external(1)',
		'C.fast_external(fast)', 'C.cdecl_external(1)', 'C.int_external(int_callback)'] {
		source = source.replace(call, '')
	}
	runtime_source := os.join_path(root, 'runtime.v')
	os.write_file(runtime_source, source)!
	generate_job := spawn os.exec([@VEXE, '-nocache', '-gc', 'none', '-o', output, fixture])
	run := os.exec([@VEXE, '-nocache', '-gc', 'none', 'run', runtime_source])
	generate := generate_job.wait()
	assert generate.exit_code == 0, generate.output
	code := os.read_file(output)!
	std_name := calling_convention_typedef_name(code, 'stdcall')
	fast_name := calling_convention_typedef_name(code, 'fastcall')
	cdecl_name := calling_convention_typedef_name(code, 'cdecl')
	plain_name := calling_convention_typedef_name(code, '')
	assert std_name != fast_name && std_name != cdecl_name && std_name != plain_name
	assert code.contains('${std_name} std = std_callback;')
	assert code.contains('${fast_name} fast = fast_callback;')
	assert code.contains('${std_name} callback;')
	assert code.contains('${plain_name} plain = default_callback;')
	assert code.contains('${plain_name} inferred_std = std_callback_callback_adapter_')
	assert code.contains('${plain_name} inferred_fast = fast_callback_callback_adapter_')
	assert code.contains('${plain_name} inferred_external = std_external_callback_adapter_')
	assert code.contains('u32 default_callback(u32 value);')
	assert code.contains('u32 default_callback(u32 value) {')
	for convention in ['stdcall', 'fastcall', 'cdecl'] {
		name := if convention == 'stdcall' {
			'std'
		} else if convention == 'fastcall' {
			'fast'
		} else {
			'cdecl'
		}
		assert code.contains('u32 VCALLCONV(${convention}) ${name}_callback(u32 value);'), code
		assert code.contains('u32 VCALLCONV(${convention}) ${name}_callback(u32 value) {'), code
		assert code.contains('u32 VCALLCONV(${convention}) ${name}_external('), code
	}
	assert code.contains('u32 VCALLCONV(stdcall) (exported_std_callback)(u32 value);')
	assert code.contains('u32 VCALLCONV(stdcall) (exported_std_callback)(u32 value) {')
	assert code.contains('#define VCALLCONV(name) __##name')
	assert code.contains('#define VCALLCONV(name) __attribute__((name))')
	$if amd64 || arm64 {
		assert code.contains('static int VCALLCONV(stdcall) int_callback_callback_adapter_')
	}

	assert run.exit_code == 0, run.output

	// A 32-bit object exposes calling-convention mismatches that x64's unified
	// ABI hides. No 32-bit C runtime or Windows linker is needed for this check.
	$if linux {
		cc := os.find_abs_path_of_executable('gcc') or { return }
		probe := os.join_path(root, 'probe.c')
		object := os.join_path(root, 'probe.o')
		os.write_file(probe, 'int probe(void) { return 0; }\n')!
		if os.exec([cc, '-m32', '-c', probe, '-o', object]).exit_code != 0 {
			return
		}
		compile := os.exec([cc, '-m32', '-Werror=incompatible-pointer-types', '-Werror=attributes',
			'-c', output, '-o', object])
		assert compile.exit_code == 0, compile.output
	}
}
