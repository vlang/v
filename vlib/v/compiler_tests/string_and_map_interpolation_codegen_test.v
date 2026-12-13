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
