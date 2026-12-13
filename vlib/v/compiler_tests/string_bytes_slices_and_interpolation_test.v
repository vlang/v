import os
import v.tempname

fn bytes_lowering_function(source string, name string) string {
	marker := '${name}('
	for line in source.split_into_lines() {
		if line.len > 0 && !line[0].is_space() && line.contains(marker) && line.ends_with(' {') {
			return source.all_after(line).all_before('\n}')
		}
	}
	panic('missing generated function ${name}')
}

fn test_string_bytes_lowering_preserves_snapshots_and_effects() {
	root := os.join_path(os.vtmp_dir(), 'string_bytes_lowering_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.cp(os.join_path(os.dir(@FILE), 'testdata', 'string_bytes_lowering.vv'), source)!
	generated := os.join_path(root, 'main.c')
	codegen := os.exec([@VEXE, '-nocache', '-o', generated, source])
	assert codegen.exit_code == 0, codegen.output
	c := os.read_file(generated)!
	for name in ['byte_sum', 'byte_find', 'byte_control', 'literal_loop', 'small_set', 'large_set',
		'not_set', 'empty_set', 'contains_set', 'wide_small', 'wide_large'] {
		body := bytes_lowering_function(c, name)
		assert !body.contains('string__bytes('), '${name}: ${body}'
	}
	assert bytes_lowering_function(c, 'large_set').contains('string__contains_u8(')
	for name in ['snapshot_loop', 'callback_loop', 'mutable_loop', 'scalar_alias_loop',
		'local_alias_loop', 'unsafe_function_loop'] {
		assert bytes_lowering_function(c, name).contains('string__bytes('), name
	}
	for mode in ['', '-prod', '-autofree'] {
		binary := os.join_path(root, 'program' + $if windows { '.exe' } $else { '' })
		compiler := if mode == '-prod' && @CCOMPILER in ['tinyc', 'tcc'] {
			'cc'
		} else {
			@CCOMPILER
		}
		mut args := [@VEXE, '-no-retry-compilation', '-nocache', '-cc', compiler]
		if mode != '' { args << mode }
		args << ['-o', binary, source]
		compiled := os.exec(args)
		assert compiled.exit_code == 0, '${mode}: ${compiled.output}'
		ran := os.exec([binary])
		assert ran.exit_code == 0, '${mode}: ${ran.output}'
		assert ran.output.trim_space() == 'ok', ran.output
	}
}

fn slice_consumer_function(source string, name string) string {
	for line in source.split_into_lines() {
		if line.len > 0 && !line[0].is_space() && line.contains('${name}(') && line.ends_with(' {') {
			return source.all_after(line).all_before('\n}')
		}
	}
	panic('missing generated function ${name}')
}

fn test_immediate_string_slice_consumers() {
	root := os.join_path(os.vtmp_dir(), 'string_slice_consumers_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.cp(os.join_path(os.dir(@FILE), 'testdata', 'string_slice_consumers.vv'), source)!
	generated := os.join_path(root, 'main.c')
	codegen := os.exec([@VEXE, '-nocache', '-o', generated, source])
	assert codegen.exit_code == 0, codegen.output
	c := os.read_file(generated)!
	for name in ['slice_equal', 'slice_reversed', 'slice_unequal', 'slice_open', 'slice_empty',
		'slice_unicode', 'emit_range', 'emit_open', 'copy_range', 'discarded_copy', 'ordered_equal',
		'ordered_write', 'ordered_copy', 'guarded_equal', 'guarded_or', 'snapshot_header'] {
		body := slice_consumer_function(c, name)
		assert body.contains('string__substr_borrowed('), '${name}: ${body}'
		assert !body.contains('string__substr('), '${name}: ${body}'
	}
	// Nested copies keep their owning snapshot and original position.
	for name in ['nested_copy', 'copy_after_read'] {
		body := slice_consumer_function(c, name)
		assert body.contains('string__substr('), '${name}: ${body}'
		assert !body.contains('string__substr_borrowed('), '${name}: ${body}'
	}
	assert slice_consumer_function(c, 'emit_range').contains('write_string_borrowed(')
	// Rewritten propagation expressions lack the source ancestry needed by the
	// immediate-consumer proof and deliberately retain the ordinary slice.
	for name in ['saved_slice', 'stored_slice', 'compare_variable', 'retained_slice', 'deferred_slice',
		'propagated_bound', 'custom_builder'] {
		assert slice_consumer_function(c, name).contains('string__substr('), name
	}
	for mode in ['', '-prod', '-autofree', '-gc none'] {
		binary := os.join_path(root, 'program' + $if windows { '.exe' } $else { '' })
		compiler := if mode == '-prod' && @CCOMPILER in ['tinyc', 'tcc'] {
			'cc'
		} else {
			@CCOMPILER
		}
		mut args := [@VEXE, '-nocache', '-no-retry-compilation', '-cc', compiler]
		if mode != '' { args << mode.split(' ') }
		args << ['-o', binary, source]
		built := os.exec(args)
		assert built.exit_code == 0, '${mode}: ${built.output}'
		run_args := if mode == '-autofree' { [binary, 'ownership'] } else { [binary] }
		ran := os.exec(run_args)
		assert ran.exit_code == 0 && ran.output.trim_space() == 'ok', '${mode}: ${ran.output}'
		for consumer in ['equal', 'write', 'copy'] {
			for bounds in [['-1', '2'], ['0', '4'], ['2', '1'], ['4', '4'], ['0', '-1']] {
				invalid := os.exec([binary, consumer, ...bounds])
				assert invalid.exit_code != 0, '${mode} ${consumer} ${bounds}: ${invalid.output}'
				assert invalid.output.contains('out of bounds'), invalid.output
				assert !invalid.output.contains('after-invalid-range'), invalid.output
			}
		}
		empty := os.exec([binary, 'empty', '4', '4'])
		assert empty.exit_code != 0 && empty.output.contains('out of bounds'), empty.output
	}
	$if !windows {
		// Newly selected private consumers must also survive module-cache reuse.
		compiler := if @CCOMPILER in ['tinyc', 'tcc'] { 'cc' } else { @CCOMPILER }
		binary := os.join_path(root, 'cached')
		for _ in 0 .. 2 {
			built := os.exec(['env', 'V3CACHE=${os.join_path(root, 'cache')}', @VEXE,
				'-no-retry-compilation', '-cc', compiler, '-o', binary, source])
			assert built.exit_code == 0, built.output
			ran := os.exec([binary])
			assert ran.exit_code == 0 && ran.output.trim_space() == 'ok', ran.output
		}
	}
}

fn test_builder_interpolation_codegen_and_runtime() {
	dir := os.join_path(os.vtmp_dir(), 'builder_interpolation_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.v')
	os.cp(os.join_path(@VMODROOT, 'vlib/v/compiler_tests/testdata/builder_interpolation.vv'), source)!
	binary := os.join_path(dir, 'program')
	normal := os.exec([@VEXE, '-nocache', '-b', 'c', '-o', binary, 'run', source])
	assert normal.exit_code == 0, normal.output
	assert normal.output.trim_space() == 'ok', normal.output
	code := os.read_file(binary + '.c')!
	line := code.all_after('void append_line(').all_after('void append_line(').all_before('\n}')
	assert line.contains('v3_i64_buf('), line
	assert line.contains('v3_builder_parts_alias('), line
	assert !line.contains('int__str('), line
	assert code.contains('v3_f64_exp_buf(')
	assert code.contains('v3_numeric_pad_buf(')
	for flags in [['-gc', 'none'], ['-prod'], ['-autofree']] {
		mut args := [@VEXE, '-nocache']
		args << flags
		$if tinyc {
			if '-prod' in flags {
				// TinyCC rejects production builds; retain the production case with GCC.
				args << ['-cc', 'gcc']
			}
		}
		args << ['run', source]
		result := os.exec(args)
		assert result.exit_code == 0, '${args}: ${result.output}'
		assert result.output.trim_space() == 'ok', result.output
	}
}

fn test_character_interpolation_with_static_width() {
	dir := os.join_path(os.vtmp_dir(), 'v3_string_interp_char_format_${tempname.unique_token()}')
	os.mkdir(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source_file := os.join_path(dir, 'main.v')
	os.write_file(source_file, "fn main() {
	println('|\${u8(`f`):1c}|')
	println('|\${u8(`f`):3c}|')
	println('|\${u8(`f`):-3c}|')
}
") or {
		panic(err)
	}
	bin := os.join_path(dir, 'app')
	compile := os.exec([@VEXE, '-nocache', source_file, '-o', bin])
	assert compile.exit_code == 0, compile.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '|f|\n|  f|\n|f  |'
}

// Written as a raw string so the escapes reach the compiler under test as typed.
const nested_it_program = r"fn main() {
	b := 'B'
	tags := ['a', 'b']
	println('1:' + 'p ${tags.map('--\${it}').join(',')}')
	println('2:' + 'p ${tags.map('--${it}').join(',')}')
	println('3:' + 'p ${tags.map('--' + it).join(',')}')
	println('4:' + 'p ${tags.filter(it != 'b').map('<\${it}>').join(',')}')
	println('5:' + 'L ${'a ${b}'}')
}
"

// A `${it}` that reaches the transform still encoded in a string literal's text has
// no binding to rename: `it` belongs to the enclosing `map`/`filter`, whose lowering
// renames it while walking the parsed body. Expanding it anyway synthesized an `it`
// that no declaration reached, and the generated C failed to build with
// `use of undeclared identifier 'it'`, which made V fall back to the stable compiler.
fn test_escaped_it_interpolation_in_map_body_compiles() {
	dir := os.join_path(os.vtmp_dir(), 'v3_nested_escaped_map_it_interp_${tempname.unique_token()}')
	os.mkdir(dir)!
	defer { os.rmdir_all(dir) or {} }
	bin := os.join_path(dir, 'v3_nested_escaped_map_it_interp_input')
	source_file := bin + '.v'
	os.write_file(source_file, nested_it_program) or { panic(err) }
	compile := os.exec([@VEXE, '-nocache', source_file, '-o', bin])
	assert compile.exit_code == 0, compile.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	lines := run.output.trim_space().split_into_lines()
	assert lines.len == 5, run.output
	// the escaped form keeps the dollar the source asked to print
	assert lines[0] == r'1:p --${it},--${it}', run.output
	// an unescaped nested interpolation still resolves the `map` binding
	assert lines[1] == '2:p --a,--b', run.output
	assert lines[2] == '3:p --a,--b', run.output
	assert lines[3] == r'4:p <${it}>', run.output
	// deeper nesting keeps expanding
	assert lines[4] == '5:L a B', run.output
}
