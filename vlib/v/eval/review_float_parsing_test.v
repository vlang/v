module eval

import math
import os
import strconv

const review_float_parsing_program = '
import strconv

fn review_float_parsing() bool {
	inputs := ["0.1", "2.5", "3", "1e-320", "4.9406564584124654e-324",
		"-1.25", ".5", "1_000.25", "2.5 units", "", "invalid", "1e", " 1.5"]
	expected := [0.1, 2.5, 3.0, 1e-320, 4.9406564584124654e-324,
		-1.25, 0.5, 1000.25, 2.5, 0.0, 0.0, 0.0, 0.0]
	for index, input in inputs {
		assert input.f64() == expected[index], input
		assert input.f32() == f32(expected[index]), input
	}
	assert "16777217".f32() == f32(16777216)
	assert "1.0000000596046448".f32() == f32(1)
	assert (strconv.atof64("1.25") or { -1.0 }) == 1.25
	assert (strconv.atof64("1.25 units") or { -1.0 }) == -1.0
	assert (strconv.atof64("1.25 units", allow_extra_chars: true) or { -1.0 }) == 1.25
	assert (strconv.atof64("1e400") or { -1.0 }) == -1.0
	assert (strconv.atof64("1e400", allow_overflow: true) or { -1.0 }) > 1.7976931348623157e308
	assert (strconv.atof64("-1e400 units", allow_overflow: true, allow_extra_chars: true) or { 0.0 }) < -1.7976931348623157e308
	options := strconv.AtoF64Param{allow_extra_chars: true}
	assert (strconv.atof64("2.5 units", options) or { -1.0 }) == 2.5
	mut failure := ""
	strconv.atof64("") or { failure = err.msg() }
	assert failure == "expected a number found an empty string"
	strconv.atof64("1.25 units") or { failure = err.msg() }
	assert failure == "extra char after number"
	strconv.atof64("invalid") or { failure = err.msg() }
	assert failure == "not a number"
	assert "Inf".f64() > 1.7976931348623157e308
	assert "-Infinity".f64() < -1.7976931348623157e308
	assert "1e400".f64() > 1.7976931348623157e308
	nan := "NaN".f64()
	assert nan != nan
	return true
}
'

fn test_eval_review_float_parsing_matches_native_and_comptime() ! {
	dir := os.join_path(os.vtmp_dir(), 'eval_review_float_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	os.write_file(path, review_float_parsing_program + '
fn main() {
	assert review_float_parsing()
	assert \$comptime(review_float_parsing())
	println("parsed")
}
')!
	compiled := os.exec([@VEXE, '-meta', '-no-parallel', '-no-prealloc', '-cc', @CCOMPILER, '-gc',
		'none', 'run', path])
	assert compiled.exit_code == 0, compiled.output
	assert compiled.output == 'parsed\n'
	os.write_file(path, review_float_parsing_program + '
fn main() {
	assert review_float_parsing()
	println("parsed")
}
')!
	interpreted := os.exec([@VEXE, '-gc', 'none', '-b', 'eval', 'run', path])
	assert interpreted.exit_code == 0, interpreted.output
	assert interpreted.output == compiled.output
}

fn test_eval_float_parser_preserves_bits_and_string_rounding_without_checker_metadata() ! {
	for comptime_mode in [false, true] {
		mut e := create()
		e.comptime_mode = comptime_mode
		for input in ['0', '-0', '1e-320', '-1e-320', '4.9406564584124654e-324', '-1e-999', '0.1',
			'1.0000000596046448', '16777217', 'inf', '-Infinity', 'NaN'] {
			parsed := e.call_float_parser([Value(input)])!
			result := parsed.value as StructValue
			value := (result.fields['data'] or { panic('missing parsed float') }) as f64
			expected := strconv.atof64(input)!
			assert math.f64_bits(value) == math.f64_bits(expected), input
			parsed_f64 := e.call_string_method(input, 'f64', [])! as f64
			parsed_f32 := e.call_string_method(input, 'f32', [])! as f64
			assert math.f64_bits(parsed_f64) == math.f64_bits(input.f64()), input
			assert math.f64_bits(parsed_f32) == math.f64_bits(f64(input.f32())), input
		}
	}
}
