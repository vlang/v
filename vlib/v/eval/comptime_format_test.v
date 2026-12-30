module eval

import math
import v.parser

fn formatted_comptime_value(source string, runtime_bindings []string) !Value {
	mut e := create()
	mut p := parser.Parser.new(&e.prefs)
	a := p.parse_text('comptime_format_test.v', source)
	e.prepare_comptime(a)!
	e.comptime_runtime_bindings = runtime_bindings
	for node in a.nodes {
		if node.kind == .const_field && node.value == 'answer' {
			return e.evaluate_comptime(a.child(&node, 0), 'main', 'comptime_format_test.v', 0)
		}
	}
	return error('test has no answer constant')
}

fn test_comptime_formatted_integers_strings_and_dynamic_counts() {
	for source, expected in {
		'fn show() string { n := -42; return "\${n:+06d}|\${n:-06d}|\${n:08x}" }\nconst answer = show()':                           '-00042|-42000|-000002a'
		'fn show() string { n := u64(0xffffffffffffffff); return "\${n:020u}|\${n:016X}" }\nconst answer = show()':                 '18446744073709551615|FFFFFFFFFFFFFFFF'
		'fn show() string { n := i64(-9223372036854775807 - 1); return "\${n:x}|\${n:+d}" }\nconst answer = show()':                '-8000000000000000|-9223372036854775808'
		'fn show() string { n := 65; return "\${n:3c}|\${n:08b}|\${n:04o}" }\nconst answer = show()':                               '  A|01000001|0101'
		'fn show() string { n := -42; return "\${n:+06x}" }\nconst answer = show()':                                                '-42'
		'fn show() string { s := "界"; return "[\${s:4s}][\${s:-4s}]" }\nconst answer = show()':                                    '[  界][界  ]'
		'fn show() string { s := "aB"; return "\${s:3r}|\${s:2R}|\${s:r}" }\nconst answer = show()':                                'aBaBaB|ABAB|'
		'fn show() string { s := "éa"; return "\${s:2R}|\${s:-010}" }\nconst answer = show()':                                      'éAéA|éa0000000'
		'fn show(width int) string { n := 7; return "\${n:0(width)d}" }\nconst answer = show(4)':                                   '0007'
		'const width = 9\nfn show() string { width := -4; n := 7; return "[\${n:(width)}]" }\nconst answer = show()':               '[7   ]'
		'fn show() string { width := -4; n := 7; return "[\${n:-(width)}][\${n:0(width)d}]" }\nconst answer = show()':              '[   7][7]'
		'fn show(width int, precision int) string { n := 1.25; return "[\${n:(width).(precision)f}]" }\nconst answer = show(6, 2)': '[  1.25]'
	} {
		assert formatted_comptime_value(source, [])! == Value(expected), source
	}
}

fn test_comptime_formatted_floats_match_runtime() {
	// The runtime e and g conversions use the C library, except the msvcrt of TinyCC
	// on Windows, which rounds incorrectly; V formats them itself there.
	for value in [0.0, -0.0, 1.25, -1.25, 9.95, 99.5, 0.1, 1e23, 1e-10, 1e-307, math.f64_from_bits(1),
		math.inf(1), math.inf(-1), math.nan(), math.f64_from_bits(u64(0xfff8000000000000))] {
		assert comptime_float_fixed(value, 0, false) == '${value:.0f}', value.str()
		assert comptime_float_fixed(value, 2, false) == '${value:.2f}', value.str()
		assert comptime_float_fixed(value, 20, false) == '${value:.20f}', value.str()
		assert comptime_float_fixed(value, 4, true) == '${value:.4}', value.str()
		assert comptime_float_scientific(value, 0, false) == '${value:.0e}', value.str()
		assert comptime_float_scientific(value, 1, false) == '${value:.1e}', value.str()
		assert comptime_float_scientific(value, 0, true) == '${value:.0g}', value.str()
		assert comptime_float_scientific(value, 2, true) == '${value:.2g}', value.str()
		assert comptime_float_scientific(value, 20, false) == '${value:.20e}', value.str()
		assert comptime_float_scientific(value, 200, false) == '${value:.200e}', value.str()
		assert comptime_float_scientific(value, 20, true) == '${value:.20g}', value.str()
	}
	// Non-finite values are spelled the same with every C library.
	negative_nan := math.f64_from_bits(u64(0xfff8000000000000))
	assert '${negative_nan:.1e}|${math.nan():.2g}|${negative_nan:.2E}|${math.inf(-1):.1e}|${math.inf(1):.2G}' == '-nan|nan|-NAN|-inf|INF'
	for source, expected in {
		'fn show() string { n := 1.25; return "\${n:e}|\${n:+14E}" }\nconst answer = show()':                           '1.250000e+00| +1.250000E+00'
		'fn show() string { n := 1.25; return "\${n:+08.2f}|\${n:-8.2f}|\${n:.1E}|\${n:.2G}" }\nconst answer = show()': '+0001.25|1.25    |1.2E+00|1.2'
		'fn show() string { n := f32(1.234567); return "\${n:.8f}|\${n:g}" }\nconst answer = show()':                   '${f32(1.234567):.8f}|${f32(1.234567):g}'
		'fn show() string { n := -0.0; return "\${n:.2f}|\${n:.2e}|\${n:.2g}|\${n:g}" }\nconst answer = show()':        '-0.00|-0.00e+00|-0|0.0'
		'fn show() string { n := 1.25; return "[\${n:08}][\${n:-08}]" }\nconst answer = show()':                        '[1.25][1.250000]'
	} {
		assert formatted_comptime_value(source, [])! == Value(expected), source
	}
}

fn test_comptime_format_preserves_scalar_alias_str_methods() {
	source := '
type Label = int
fn (n Label) str() string { return "N:" + int(n).str() }
fn show() string {
	n := Label(-42)
	return "\${n:10}|\${n:d}|\${n:06d}|\${n:-06d}|\${n:x}|\${n:6x}|\${n:06x}|\${n:+d}|\${n:+06d}"
}
const answer = show()
'
	assert formatted_comptime_value(source, [])! == Value('     N:-42|N:-42|N:-42|N:-420|N:-42| N:-42|0N:-42|N:-42|N:-42')
}

fn test_comptime_format_preserves_flow_and_evaluation_order() {
	source := '
fn fail() !int { return error("failed") }
fn show() string {
	mut width := 2
	first := "\${fail() or { width++; 7 }:(width)}"
	second := "\${fail() or { return first + "!" }:04d}"
	return second
}
const answer = show()
'
	assert formatted_comptime_value(source, [])! == Value('  7!')
	assert formatted_comptime_value('fn show() string { if false { return "\${1:999999999999999999}" }; return "ok" }\nconst answer = show()', [])! == Value('ok')
}

fn test_comptime_format_counts_respect_runtime_bindings_and_limits() {
	formatted_comptime_value('const width = 4\nconst answer = "\${7:(width)}"', ['width']) or {
		assert err.msg().contains('runtime binding `width`'), err.msg()
		for source in [
			'const answer = "\${1:16777217}"',
			'const answer = "\${1:99999999999999999999999999}"',
			'const answer = "\${1.0:.16777216f}"',
			'const answer = "\${"ab":16777216r}"',
			'const width = 16777217\nconst answer = "\${1:(width)}"',
			'const width = -9223372036854775807 - 1\nconst answer = "\${1:(width)}"',
		] {
			formatted_comptime_value(source, []) or {
				assert err.msg().contains('16 MiB value limit'), err.msg()
				continue
			}
			assert false, source
		}
		return
	}
	assert false, 'a runtime width must not resolve to a same-named constant'
}

fn test_comptime_format_checks_literal_tail_before_appending() {
	source := 'const answer = "\${1:16777216}tail"'
	formatted_comptime_value(source, []) or {
		assert err.msg().contains('16 MiB value limit'), err.msg()
		return
	}
	assert false, 'the literal tail exceeded the limit'
}

fn test_comptime_float_fixed_preserves_shortest_digits_that_fit() {
	assert comptime_float_fixed(0.005, 18, false) == '0.005000000000000000'
	assert comptime_float_fixed(6157934977475107.0, 0, false) == '6157934977475107'
	assert comptime_float_fixed(8068285150000.0, 3, false) == '8068285150000.000'
	assert comptime_float_fixed(0.125, 2, false) == '0.13'
}
