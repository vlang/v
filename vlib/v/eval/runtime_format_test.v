module eval

import os
import v.flat
import v.parser

fn runtime_format_matches_native(source string) string {
	dir := os.join_path(os.vtmp_dir(), 'eval_runtime_format_${os.getpid()}_${source.len}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'format.v')
	os.write_file(path, source) or { panic(err) }
	compiled := os.exec([@VEXE, '-no-parallel', '-cc', @CCOMPILER, '-gc', 'none', 'run', path])
	assert compiled.exit_code == 0, compiled.output
	mut e := create()
	e.run_text(source) or { panic(err.msg() + '\n' + e.stdout()) }
	assert e.stdout() == compiled.output
	return e.stdout()
}

fn test_eval_static_integer_formats_match_compiled_execution() {
	output := runtime_format_matches_native('enum Big as u64 { high = 0xffff_ffff_ffff_ffff }
fn main() {
	byte := u8(10)
	negative := i64(-42)
	large := u64(0xffff_ffff_ffff_ffff)
	mode := u32(0o700)
	wrapped := u8(250) + u8(10)
	println("\${byte:02x}|\${byte:04X}|\${mode:o}|\${byte:08b}")
	println("\${negative:06d}|\${negative:8x}|\${negative:-8d}")
	println("\${byte:+05}|\${negative:+07}|\${byte:-+06}")
	println("\${large:x}|\${large:022u}|\${u64(Big.high):x}")
	println("\${wrapped:02x}|\${wrapped:03}")
}
')
	assert output.starts_with('0a|000A|700|00001010\n')
	assert output.ends_with('04|004\n')
}

fn test_eval_string_and_character_widths_match_compiled_execution() {
	output := runtime_format_matches_native('fn main() {
	label := "compiled"
	accent := "é"
	wide := "界"
	combining := "é"
	code := rune(233)
	println("[\${label:-12s}][\${label:12}]")
	println("[\${accent:4s}][\${wide:-4s}][\${combining:4s}]")
	println("[\${code:4c}][\${code:04x}][\${65:c}]")
}
')
	assert output.ends_with('[   é][00e9][A]\n')
}

fn test_eval_float_precision_and_padding_match_compiled_execution() {
	output := runtime_format_matches_native('fn main() {
	value := 12.5
	negative := -0.0
	small := 0.00000125
	large := 1234567.0
	println("[\${value:7.2f}][\${value:.3}][\${value:+09.2f}]")
	println("[\${value:-+010.2f}][\${negative:.2f}][\${negative:.2}]")
	println("[\${small:.2e}][\${large:.3G}][\${small:.3}]")
	println("[\${value:+014.2e}][\${value:014.2e}]")
	println("[\${0.125:.2f}][\${2.5:.0f}][\${f32(0.1):.8f}]")
}
')
	assert output.starts_with('[  12.50][12.5][+00012.50]\n')
	assert output.contains('[-0.00][-0]')
}

fn test_eval_formatted_expressions_execute_once_in_source_order() {
	output := runtime_format_matches_native('struct Counter { mut: value int }
fn next(mut counter Counter) int { counter.value++; return counter.value }
fn main() {
	mut counter := Counter{}
	text := "\${next(mut counter):02x}:\${next(mut counter):02x}:\${counter.value:02x}"
	assert counter.value == 2
	assert text == "01:02:02"
	println(text)
}
')
	assert output == '01:02:02\n'
}

fn test_eval_unsupported_and_unbounded_formats_fail_explicitly() {
	for raw in ['(width)x', '#x', 'p', 'q', '99999999999999999999d', '.99999999999999999999f'] {
		parse_runtime_format(raw) or {
			assert err.msg().contains('interpolation'), err.msg()
			continue
		}
		assert false, raw
	}
	mut e := create()
	for raw in ['.2d', '-05d', '+x'] {
		e.runtime_format_value(Value(i64(9)), flat.source_type_int, parse_runtime_format(raw)!) or {
			assert err.msg().contains('not supported') || err.msg().contains('require'), err.msg()
			continue
		}
		assert false, raw
	}
	e.run_text('fn main() { value := 1; println("\${value:p}") }') or {
		assert err.msg().contains('unsupported interpolation format'), err.msg()
		return
	}
	assert false
}

fn test_eval_formatted_interpolation_stays_unavailable_at_compile_time() {
	mut e := create()
	mut p := parser.Parser.new(&e.prefs)
	a := p.parse_text('runtime_format_comptime.v', 'const answer = "\${10:02x}"')
	e.prepare_comptime(a) or { panic(err) }
	for node in a.nodes {
		if node.kind == .const_field && node.value == 'answer' {
			e.evaluate_comptime(a.child(&node, 0), 'main', 'runtime_format_comptime.v', 0) or {
				assert err.msg().contains('formatted string interpolation is not supported at compile time')
				return
			}
		}
	}
	assert false
}
