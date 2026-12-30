module eval

import math
import strconv
import v.flat

const runtime_format_width_limit = 1024 * 1024
const runtime_format_precision_limit = 1024

struct RuntimeFormat {
mut:
	width         int
	precision     int
	has_precision bool
	left          bool
	zero          bool
	plus          bool
	verb          u8
}

fn parse_runtime_format(raw string) !RuntimeFormat {
	if raw.len == 0 || raw.len > 64 || raw.contains('(') || raw.contains(')') {
		return error('v.eval: unsupported interpolation format `${raw}`; only bounded static formats are supported')
	}
	mut format := RuntimeFormat{}
	mut index := 0
	for index < raw.len && raw[index] in [`-`, `+`, `0`] {
		match raw[index] {
			`-` { format.left = true }
			`+` { format.plus = true }
			else { format.zero = true }
		}
		index++
	}
	for index < raw.len && raw[index] >= `0` && raw[index] <= `9` {
		format.width = format.width * 10 + int(raw[index] - `0`)
		if format.width > runtime_format_width_limit {
			return error('v.eval: interpolation width exceeds ${runtime_format_width_limit}')
		}
		index++
	}
	if index < raw.len && raw[index] == `.` {
		format.has_precision = true
		index++
		start := index
		for index < raw.len && raw[index] >= `0` && raw[index] <= `9` {
			format.precision = format.precision * 10 + int(raw[index] - `0`)
			if format.precision > runtime_format_precision_limit {
				return error('v.eval: interpolation precision exceeds ${runtime_format_precision_limit}')
			}
			index++
		}
		if index == start { return error('v.eval: interpolation precision requires digits') }
	}
	if index < raw.len {
		format.verb = raw[index]
		index++
	}
	if index != raw.len || format.verb !in [u8(0), `d`, `u`, `b`, `o`, `x`, `X`, `c`, `s`, `f`,
		`e`, `E`, `g`, `G`] {
		return error('v.eval: unsupported interpolation format `${raw}`')
	}
	if !format.has_precision && format.verb in [`e`, `E`] {
		format.has_precision = true
		format.precision = 6
	}
	return format
}

fn (mut e Eval) eval_runtime_string_format_flow(node &flat.Node) !FlowSignal {
	if e.comptime_mode {
		return error('vmeta: formatted string interpolation is not supported at compile time')
	}
	if node.children_count != 1 { return error('v.eval: malformed formatted interpolation') }
	format := parse_runtime_format(node.typ_text())!
	expression := e.child(node, 0)
	signal := e.eval_expr_flow(expression)!
	if signal.kind != .normal { return signal }
	return value_flow(Value(e.runtime_format_value(flow_value(signal), e.infer_expr_type_name(expression), format)!))
}

fn (mut e Eval) runtime_display_string(value Value, source_type u32) !string {
	if value is i64 || value is f64 {
		return e.comptime_display_string(value, source_type)
	}
	if value is EnumValue {
		if e.comptime_unaliased_type(value.type_name) !in e.enum_types {
			return e.comptime_display_string(Value(value.value), value.type_name)
		}
	}
	return e.display_string(value)
}

fn runtime_format_pad(value string, format RuntimeFormat, numeric bool) string {
	if format.width <= 0 { return value }
	if numeric && format.zero && !format.left {
		if value.len >= format.width { return value }
		padding := '0'.repeat(format.width - value.len)
		if value.len > 0 && value[0] in [`-`, `+`] {
			return value[..1] + padding + value[1..]
		}
		return padding + value
	}
	// The compiled formatter supplies V's display-width rules for Unicode text.
	width := if format.left { -format.width } else { format.width }
	return '${value:(width)}'
}

fn runtime_format_float(value f64, format RuntimeFormat) !string {
	if !format.has_precision {
		return error('v.eval: float format requires a static precision')
	}
	precision := format.precision
	mut text := match format.verb {
		0 { runtime_format_float_trimmed(value, precision)! }
		`f` { runtime_format_float_fixed(value, precision) }
		`e`, `E`, `g`, `G` { runtime_format_native_float(value, precision, format.verb)! }
		else { return error('v.eval: unsupported floating-point interpolation format') }
	}
	if format.plus && !text.starts_with('-') && !text.starts_with('+') { text = '+' + text }
	// Scientific and general formats use space padding in the native formatter;
	// fixed formats also space-pad non-finite values.
	zero := (format.verb in [u8(0), `f`] || format.plus)
		&& text.to_lower().trim_left('+-') !in ['inf', 'nan']
	return runtime_format_pad(text, format, zero)
}

fn runtime_format_float_fixed(value f64, precision int) string {
	// Use the native fixed formatter, including its rounding and signed zero.
	width := 0
	return '${value:(width).(precision)f}'
}

fn runtime_format_float_trimmed(value f64, precision int) !string {
	if value == 0 { return if math.signbit(value) { '-0' } else { '0' } }
	magnitude := math.abs(value)
	text := if math.is_nan(value) || math.is_inf(value, 0)
		|| (magnitude >= 0.00001 && magnitude < 999999.0) {
		runtime_format_float_fixed(value, precision)
	} else {
		runtime_format_native_float(value, if precision > 0 { precision - 1 } else { 0 }, `e`)!
	}
	mantissa_end := text.index('e') or { text.len }
	dot := text[..mantissa_end].index('.') or { return text }
	mut end := mantissa_end
	for end > dot + 1 && text[end - 1] == `0` { end-- }
	if end == dot + 1 { end-- }
	return text[..end] + text[mantissa_end..]
}

fn (mut e Eval) runtime_format_value(value Value, source_type u32, format RuntimeFormat) !string {
	if value is string {
		if format.verb !in [u8(0), `s`] || format.has_precision || format.plus || format.zero {
			return error('v.eval: unsupported string interpolation format')
		}
		return runtime_format_pad(value, format, false)
	}
	if value is f64 {
		if format.verb == 0 && !format.has_precision && !format.plus {
			if format.zero { return error('v.eval: zero float padding requires a precision') }
			return runtime_format_pad(e.runtime_display_string(value, source_type)!, format, false)
		}
		return runtime_format_float(value, format)
	}
	if value is i64 || value is EnumValue {
		mut typ := e.comptime_numeric_type(source_type)
		mut is_enum := false
		if value is EnumValue {
			typ = e.comptime_numeric_type(value.type_name)
			is_enum = value.type_name in e.enum_types
		}
		if format.verb == 0 && !format.plus && (is_enum || typ == flat.source_type_rune) {
			if format.has_precision { return error('v.eval: precision requires a float') }
			if format.zero {
				return error('v.eval: zero padding requires an explicit numeric format')
			}
			return runtime_format_pad(e.runtime_display_string(value, source_type)!, format, false)
		}
		if format.has_precision {
			return error('v.eval: integer interpolation precision is not supported')
		}
		if format.verb !in [u8(0), `d`, `u`, `b`, `o`, `x`, `X`, `c`] {
			return error('v.eval: unsupported integer interpolation format')
		}
		number := e.comptime_integer_cast(e.value_as_int(value)!, typ)
		if format.verb == `c` {
			if format.plus {
				return error('v.eval: character interpolation does not support a sign')
			}
			return runtime_format_pad(rune(u32(number)).str(), format, false)
		}
		if format.left && format.zero && !format.plus {
			return error('v.eval: combined left and zero integer padding is not supported')
		}
		base := match format.verb {
			`b` { 2 }
			`o` { 8 }
			`x`, `X` { 16 }
			else { 10 }
		}
		if format.plus && base != 10 {
			return error('v.eval: sign flags require decimal interpolation')
		}
		precision := custom_integer_width(typ)
		mut text := if precision > 0 {
			format_custom_integer(number, precision, base)
		} else if typ in [flat.source_type_u8, flat.source_type_u16, flat.source_type_u32,
			flat.source_type_u64, flat.source_type_uint, flat.source_type_char] {
			strconv.format_uint(u64(number), base)
		} else {
			strconv.format_int(number, base)
		}
		if format.verb == `X` { text = text.to_upper() }
		if format.plus && !text.starts_with('-') { text = '+' + text }
		return runtime_format_pad(text, format, true)
	}
	if format.verb == 0 && !format.has_precision && !format.zero && !format.plus {
		return runtime_format_pad(e.display_string(value)!, format, false)
	}
	return error('v.eval: unsupported formatted value `${e.runtime_type_name(value)}`')
}

fn format_custom_integer(value i64, width int, base int) string {
	if base == 10 { return value.str() }
	return strconv.format_uint(u64(value) & ((u64(1) << width) - 1), base)
}
