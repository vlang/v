import os

fn test_msvc_rejects_non_windows_targets_before_c_compilation() {
	root := os.join_path(os.vtmp_dir(), 'msvc_target_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'hello.v')
	os.write_file(source, 'fn main() {}')!
	for target in ['linux', 'macos', 'freebsd'] {
		for compiler in ['msvc', 'cl', 'cl.exe'] {
			result := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-os', target, '-cc',
				compiler, '-o', os.join_path(root, 'hello.c'), source])
			assert result.exit_code != 0
			assert result.output.contains('MSVC requires a Windows target; cannot compile target `${target}`'), result.output
			assert !result.output.contains('Cannot open include file'), result.output
		}
	}
}

fn test_windows_executable_suffix_does_not_rename_generated_c() {
	root := os.join_path(os.vtmp_dir(), 'windows_c_output_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'hello.v')
	os.write_file(source, 'fn main() { println("hello") }')!
	for backend in ['c'] {
		output := os.join_path(root, 'hello_${backend}')
		result := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-gc', 'none', '-os', 'windows',
			'-b', backend, '-cc', $if windows { 'cc' } $else { '/usr/bin/false' }, '-o', output,
			source])
		$if windows {
			assert result.exit_code == 0, result.output
			assert os.is_file(output + '.exe')
		} $else {
			// C is retained before a deliberately failing compiler, without a Windows SDK.
			assert result.exit_code != 0
		}
		assert os.is_file(output + '.c')
		assert !os.exists(output + '.exe.c')
	}
}

const vinix_selector_vexe = @VEXE
const vinix_selector_test_dir = os.join_path(os.dir(@FILE), 'testdata', 'v3_linker_symbol_cast')
const vinix_codegen_edges_test_dir = os.join_path(os.dir(@FILE), 'testdata',
	'v3_vinix_codegen_edges')

fn test_nofloat_integer_map_formatting_does_not_require_sse() {
	$if !linux || !amd64 {
		return
	}
	os.find_abs_path_of_executable('gcc') or { return }
	root := os.join_path(os.temp_dir(), 'v3_nofloat_map_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	input := os.join_path(root, 'main.v')
	output := os.join_path(root, 'map_format')
	os.write_file(input, "fn main() { println({'count': 1}) }\n") or { panic(err) }
	result := os.exec([vinix_selector_vexe, '-no-retry-compilation', '-nocache', '-no-closures',
		'-gc', 'none', '-nofloat', '-cc', 'gcc', '-cflags', '-mno-sse -mno-sse2 -msoft-float',
		'-o', output, input])
	assert result.exit_code == 0, result.output
	run := os.exec([output])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == "{'count': 1}", run.output
}

fn test_v3_preserves_vinix_style_selectors_and_linker_symbol_casts() {
	root := os.join_path(os.temp_dir(), 'v3_vinix_selectors_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	out := os.join_path(root, 'out.c')
	input := os.join_path(vinix_selector_test_dir, 'main.v')
	result :=
		os.exec([vinix_selector_vexe, '-nocache', '-os', 'vinix', '-target-libc-headers',
			'-enable-globals', '-no-closures', '-o', '${out}', input])
	assert result.exit_code == 0, result.output
	code := os.read_file(out) or { panic(err) }
	assert code.contains('void main__kernel_entry(void)'), code
	assert code.contains('use_pointer(name.str);'), code
	assert !code.contains('closure__'), code
	assert code.contains('u64 address = (u64)((void*)(linker_symbol));'), code
	assert code.contains('u64 text_phys = (address - virtual_base) + physical_base;'), code
	assert code.contains('device__initialise();'), code
	assert !code.contains('device__Device__initialise'), code
}

fn test_v3_preserves_vinix_kernel_codegen_edges() {
	root := os.join_path(os.temp_dir(), 'v3_vinix_codegen_edges_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	out := os.join_path(root, 'out.c')
	input := os.join_path(vinix_codegen_edges_test_dir, 'main.v')
	result :=
		os.exec([vinix_selector_vexe, '-nocache', '-os', 'vinix', '-arch', 'arm64',
			'-target-libc-headers', '-enable-globals', '-no-closures', '-nofloat', '-o', '${out}',
			input])
	assert result.exit_code == 0, result.output
	code := os.read_file(out) or { panic(err) }
	assert code.contains('u32 __order_snapshot_0 = value;'), code
	assert code.contains('char* __order_snapshot_1 = (char*)(name.str);'), code
	assert code.contains('consume_name(name.str);'), code
	assert code.contains('return consume_order(__order_snapshot_0, __order_snapshot_1, __order_snapshot_2,'), code
	assert code.contains('u64 old = (*(*entry));'), code
	assert !code.contains('u64* old ='), code
	assert code.contains('main__Segment_is_writable(&segments[0])'), code
	assert code.contains('power__Segment__is_writable(&segments[0])'), code
	assert code.contains('v_free(pointer);'), code
	assert !code.contains('main__free('), code
	assert !code.contains('inline bool f32__eq_epsilon('), code
	assert !code.contains('inline string f32__str('), code
	assert !code.contains('inline string f64__str('), code
}
