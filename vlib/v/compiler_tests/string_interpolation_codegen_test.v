import os
import v.tempname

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
