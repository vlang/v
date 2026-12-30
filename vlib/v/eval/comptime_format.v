module eval

import math
import strconv
import v.flat

struct ComptimeStringFormat {
mut:
	width         int
	precision     int = -1
	verb          u8
	left          bool
	zero          bool
	plus          bool
	dynamic_width bool
}

fn (mut e Eval) comptime_parse_string_format(format string) !ComptimeStringFormat {
	mut f := ComptimeStringFormat{}
	mut i := 0
	for i < format.len && format[i] in [`-`, `+`, `0`] {
		match format[i] {
			`-` { f.left = true }
			`+` { f.plus = true }
			`0` { f.zero = true }
			else {}
		}
		i++
	}
	if i < format.len && (format[i].is_digit() || format[i] == `(`) {
		f.dynamic_width = format[i] == `(`
		width, next := e.comptime_format_count(format, i)!
		f.width = width
		i = next
		if f.dynamic_width && f.zero {
			// The runtime zero-padding helper treats nonpositive widths as a no-op.
			if f.width < 0 { f.width = 0 }
			f.left = false
		} else if f.dynamic_width {
			if f.left { f.width = -f.width }
			f.left = f.width < 0
			if f.left { f.width = -f.width }
		}
	}
	if i < format.len && format[i] == `.` {
		i++
		precision, next := e.comptime_format_count(format, i)!
		f.precision = if precision < 0 { 6 } else { precision }
		i = next
	}
	if i < format.len {
		f.verb = format[i]
		i++
	}
	if i != format.len || f.verb !in [u8(0), `d`, `u`, `x`, `X`, `o`, `b`, `c`, `s`, `S`, `e`,
		`E`, `f`, `F`, `g`, `G`, `r`, `R`, `p`] {
		return error('vmeta: invalid string interpolation format `${format}`')
	}
	if f.precision < 0 && f.verb in [`e`, `E`] {
		f.precision = 6
	}
	return f
}

fn (mut e Eval) comptime_format_count(format string, start int) !(int, int) {
	if start >= format.len {
		return error('vmeta: missing width or precision in string interpolation')
	}
	if format[start] == `(` {
		end := format.index_after(')', start + 1) or {
			return error('vmeta: unclosed dynamic string interpolation format')
		}
		mut name := format[start + 1..end]
		negative := name.starts_with('-')
		if negative { name = name[1..] }
		if name.len == 0 || !(name[0].is_letter() || name[0] == `_`)
			|| name.bytes().any(!it.is_alnum() && it != `_`) {
			return error('vmeta: a dynamic string interpolation format requires an integer binding')
		}
		e.comptime_step()!
		value := e.eval_ident(name)!
		if value !is i64 {
			return error('vmeta: a dynamic string interpolation format requires an integer binding')
		}
		if value < -comptime_string_max_len || value > comptime_string_max_len {
			return error('vmeta: compile-time string exceeds the 16 MiB value limit')
		}
		return if negative { -int(value) } else { int(value) }, end + 1
	}
	mut i := start
	mut count := 0
	for i < format.len && format[i].is_digit() {
		digit := int(format[i] - `0`)
		if count > (comptime_string_max_len - digit) / 10 {
			return error('vmeta: compile-time string exceeds the 16 MiB value limit')
		}
		count = count * 10 + digit
		i++
	}
	if i == start {
		return error('vmeta: missing width or precision in string interpolation')
	}
	return count, i
}

fn (mut e Eval) comptime_format_string(value Value, source_type u32, format string) !string {
	underlying := e.comptime_unaliased_type(source_type)
	if flat.source_type_shape(underlying).has(.option_type) {
		payload_type := flat.source_type_syntax(underlying).raw_base()
		payload := if value is VoidValue || !e.value_is_truthy(value) {
			e.zero_value_for_type_name(payload_type)!
		} else {
			e.unwrap_option_like(value)
		}
		return e.comptime_format_string(payload, payload_type, format)
	}
	if flat.source_type_shape(underlying).has(.pointer)
		|| underlying in [flat.source_type_voidptr, flat.source_type_byteptr, flat.source_type_charptr] {
		return error('vmeta: pointer formatting is not available at compile time')
	}
	f := e.comptime_parse_string_format(format)!
	typ := e.comptime_numeric_type(source_type)
	if typ == flat.source_type_char && value is i64 && (value < 0 || value > 127) {
		return error('vmeta: non-ASCII char formatting depends on the target C compiler signedness; use a rune or an integer conversion')
	}
	if f.verb == `p` {
		return error('vmeta: pointer formatting is not available at compile time')
	}
	if f.precision >= 0 && value !is f64 {
		return error('vmeta: precision specification only valid for float types')
	}
	if f.verb in [`s`, `S`] {
		text := e.comptime_display_string(value, source_type)!
		return comptime_pad_string(text,
			if f.verb == `S` || f.plus || (f.zero && !f.left) { 0 } else { f.width }, f.left,
			false)
	}
	if _ := e.type_alias_info_in_module(source_type, e.current_module_name()) {
		if !(f.verb == `c` && comptime_is_integer_type(underlying))
			&& !(value is string && f.verb in [`r`, `R`]) {
			return e.comptime_format_alias(value, source_type, f)
		}
	}
	mut text := ''
	mut zero := f.zero
	mut plus := f.plus
	left := f.left
	mut width := f.width
	if value is string && f.verb in [`r`, `R`] {
		if f.left || f.plus || f.dynamic_width {
			return e.comptime_display_string(value, source_type)
		}
		if value.len > 0 && width > comptime_string_max_len / value.len {
			return error('vmeta: compile-time string exceeds the 16 MiB value limit')
		}
		repeated := value.repeat(width)
		return if f.verb == `R` { repeated.to_upper_ascii() } else { repeated }
	}
	if value is f64 {
		number := if typ == flat.source_type_f32 { f64(f32(value)) } else { value }
		if f.precision >= 0 && f.verb in [u8(0), `f`, `e`, `E`, `g`, `G`] {
			// Leave space for the sign, decimal point and the largest finite f64's
			// integer part before any formatter allocates its output.
			if f.precision > comptime_string_max_len - 312 {
				return error('vmeta: compile-time string exceeds the 16 MiB value limit')
			}
			text = match f.verb {
				`e`, `E` { comptime_float_scientific(number, f.precision, false) }
				`g`, `G` { comptime_float_scientific(number, f.precision, true) }
				else { comptime_float_fixed(number, f.precision, f.verb == 0) }
			}
			if f.verb in [`E`, `G`] { text = text.to_upper_ascii() }
			// Scientific/general formats use spaces; a sign flag applies its
			// padding after the numeric conversion, matching the transformer.
			if f.verb in [`e`, `E`, `g`, `G`] && !plus { zero = false }
		} else if format in ['g', 'G'] {
			text = if typ == flat.source_type_f32 { f32(number).strg() } else { number.strg() }
			if f.verb == `G` { text = text.to_upper_ascii() }
		} else if plus && width > 0 && f.verb in [u8(0), `g`, `G`] {
			text = if f.verb == 0 {
				e.comptime_display_string(value, source_type)!
			} else {
				if typ == flat.source_type_f32 { f32(number).strg() } else { number.strg() }
			}
			if f.verb == `G` { text = text.to_upper_ascii() }
		} else {
			text = e.comptime_display_string(value, source_type)!
			plus = false
			zero = f.zero && left && f.verb == 0
			if f.verb != 0 || (f.zero && !left) { width = 0 }
		}
		if left && f.precision >= 0 { zero = false }
	} else if value is i64 || value is EnumValue {
		integer := if value is EnumValue { value.value } else { value as i64 }
		converted := if comptime_is_integer_type(typ) {
			e.comptime_integer_cast(integer, typ)
		} else {
			integer
		}
		if f.verb == `c` {
			text = rune(converted).str()
			zero = false
			plus = false
		} else if f.verb in [`b`, `o`, `x`, `X`] {
			if plus {
				return if value is EnumValue {
					e.comptime_display_string(Value(converted), typ)!
				} else {
					e.comptime_display_string(value, source_type)!
				}
			}
			base := match f.verb {
				`b` { 2 }
				`o` { 8 }
				else { 16 }
			}
			text = if typ in [flat.source_type_u8, flat.source_type_u16, flat.source_type_u32,
				flat.source_type_u64, flat.source_type_uint] {
				strconv.format_uint(u64(converted), base)
			} else {
				strconv.format_int(converted, base)
			}
			if f.verb == `X` { text = text.to_upper_ascii() }
			plus = false
			if left { zero = false }
		} else if value is EnumValue && f.verb == 0 {
			text = e.comptime_display_string(value, source_type)!
			zero = false
			plus = false
		} else if typ == flat.source_type_rune && !f.zero && !f.plus {
			text = e.comptime_display_string(value, source_type)!
		} else {
			text = if typ in [flat.source_type_u8, flat.source_type_u16, flat.source_type_u32,
				flat.source_type_u64, flat.source_type_uint] {
				u64(converted).str()
			} else {
				converted.str()
			}
			if f.verb == `u` && plus {
				// The runtime sign form only applies to signed decimal values.
				plus = false
				zero = false
				width = 0
			}
		}
	} else {
		text = e.comptime_display_string(value, source_type)!
		zero = f.zero && left && f.verb == 0
		plus = false
		if f.verb == `S` || f.plus || (f.zero && !left) { width = 0 }
	}
	if plus && !text.starts_with('-') && !text.starts_with('+') { text = '+' + text }
	if zero && value is f64 {
		start := if text.starts_with('-') || text.starts_with('+') { 1 } else { 0 }
		if text.len <= start || !text[start].is_digit() { zero = false }
	}
	if f.plus && left { zero = false }
	return comptime_pad_string(text, width, left, zero)
}

fn (mut e Eval) comptime_format_alias(value Value, source_type u32, f ComptimeStringFormat) !string {
	mut text := e.comptime_display_string(value, source_type)!
	if f.verb == `X` { text = text.to_upper_ascii() }
	// Numeric aliases retain their str method in the runtime transformer. Only
	// character conversion uses their primitive storage; padding wraps the text.
	if f.plus || f.precision >= 0 { return text }
	if f.zero && f.left && f.verb in [u8(0), `d`, `u`] {
		return comptime_pad_string(text, f.width, true, true)
	}
	if f.zero && !f.left && f.verb in [`b`, `o`, `x`, `X`] {
		return comptime_pad_string(text, f.width, false, true)
	}
	if (!f.zero || f.left) && f.verb in [u8(0), `d`, `u`, `b`, `o`, `x`, `X`] {
		return comptime_pad_string(text, f.width, f.left, false)
	}
	return text
}

fn comptime_pad_string(text string, width int, left bool, zero bool) !string {
	visible := if zero { text.len } else { comptime_string_display_width(text) }
	padding := if width > visible { width - visible } else { 0 }
	if text.len > comptime_string_max_len - padding {
		return error('vmeta: compile-time string exceeds the 16 MiB value limit')
	}
	if padding == 0 { return text }
	pad := if zero { '0'.repeat(padding) } else { ' '.repeat(padding) }
	if left { return text + pad }
	if zero && (text.starts_with('-') || text.starts_with('+')) {
		return text[..1] + pad + text[1..]
	}
	return pad + text
}

// Keep the same display-width rules as the C backend's interpolation helper.
fn comptime_string_display_width(text string) int {
	mut width := 0
	mut join := false
	for ch in text.runes() {
		if ch == 0x200d {
			join = true
			continue
		}
		if (ch >= 0x0300 && ch <= 0x036f) || (ch >= 0x1ab0 && ch <= 0x1aff)
			|| (ch >= 0x1dc0 && ch <= 0x1dff) || (ch >= 0x20d0 && ch <= 0x20ff)
			|| (ch >= 0xfe00 && ch <= 0xfe0f) || (ch >= 0xfe20 && ch <= 0xfe2f)
			|| (ch >= 0x1f3fb && ch <= 0x1f3ff) || ch == 0x0e31
			|| (ch >= 0x0e34 && ch <= 0x0e3a) || (ch >= 0x0e47 && ch <= 0x0e4e) {
			continue
		}
		if join {
			join = false
			continue
		}
		wide := (ch >= 0x1100 && ch <= 0x115f) || (ch >= 0x2329 && ch <= 0x232a)
			|| (ch >= 0x2e80 && ch <= 0xa4cf) || (ch >= 0xac00 && ch <= 0xd7a3)
			|| (ch >= 0xf900 && ch <= 0xfaff) || (ch >= 0xfe10 && ch <= 0xfe19)
			|| (ch >= 0xfe30 && ch <= 0xfe6f) || (ch >= 0xff00 && ch <= 0xff60)
			|| (ch >= 0xffe0 && ch <= 0xffe6) || (ch >= 0x1f000 && ch <= 0x1faff)
		width += if wide { 2 } else { 1 }
	}
	return width
}

fn comptime_float_fixed(value f64, precision int, trim bool) string {
	if !math.is_finite(value) { return value.str() }
	negative := math.signbit(value)
	magnitude := if negative { -value } else { value }
	if trim && value == 0 { return if negative { '-0' } else { '0' } }
	if trim && (magnitude < 0.00001 || magnitude >= 999999.0) {
		return comptime_trim_float(comptime_float_scientific(value,
			if precision > 0 { precision - 1 } else { 0 }, false))
	}
	// Match fixed interpolation by rounding only if the shortest digits
	// extend beyond the requested decimal places.
	mut decimal := strconv.f64_to_str(magnitude, 18)
	shortest := decimal.all_before('e').trim_right('0')
	fraction := if dot := shortest.index('.') { shortest.len - dot - 1 } else { 0 }
	if fraction - decimal.all_after('e').int() > precision {
		rounder := 0.5 * math.pow(10.0, -f64(if precision > 35 { 35 } else { precision }))
		decimal = strconv.f64_to_str(magnitude + rounder, 18)
	}
	mantissa := decimal.all_before('e')
	exponent := decimal.all_after('e').int()
	digits := mantissa.replace('.', '')
	point := (mantissa.index('.') or { mantissa.len }) + exponent
	whole := if point > 0 { point } else { 1 }
	mut out := []u8{cap: whole + precision + 2}
	if negative { out << `-` }
	for i in 0 .. whole + precision {
		if i == whole { out << `.` }
		digit := if point <= 0 { i + point - 1 } else { i }
		out << if digit >= 0 && digit < digits.len { digits[digit] } else { u8(`0`) }
	}
	text := out.bytestr()
	return if trim { comptime_trim_float(text) } else { text }
}

fn comptime_trim_float(text string) string {
	mantissa := text.all_before('e')
	if !mantissa.contains('.') { return text }
	trimmed := mantissa.trim_right('0').trim_right('.')
	return trimmed + text[mantissa.len..]
}

fn comptime_float_scientific(value f64, precision int, general bool) string {
	if !math.is_finite(value) {
		word := if math.is_nan(value) { 'nan' } else { 'inf' }
		return if math.signbit(value) { '-' + word } else { word }
	}
	negative := math.signbit(value)
	sign := if negative { '-' } else { '' }
	// 1074 fractional digits represent every finite binary64 exactly. Rounding
	// those digits ties-to-even matches the runtime e/g conversion independently
	// of the host C library and locale, including subnormal values.
	exact := strconv.f64_to_str_lnd1(if negative { -value } else { value }, 1074)
	point := exact.index('.') or { exact.len }
	all_digits := exact.replace('.', '')
	mut first := 0
	for first < all_digits.len && all_digits[first] == `0` { first++ }
	mut exponent := if first < all_digits.len { point - first - 1 } else { 0 }
	digits := if first < all_digits.len { all_digits[first..] } else { '0' }
	count := if general {
		if precision > 0 { precision } else { 1 }
	} else {
		precision + 1
	}
	mut rounded := digits[..if count < digits.len { count } else { digits.len }].bytes()
	if count < digits.len {
		next := digits[count]
		sticky := digits[count + 1..].bytes().any(it != `0`)
		if next > `5` || (next == `5` && (sticky || (rounded[count - 1] - `0`) % 2 == 1)) {
			mut i := rounded.len - 1
			for i >= 0 && rounded[i] == `9` {
				rounded[i] = `0`
				i--
			}
			if i >= 0 {
				rounded[i]++
			} else {
				rounded[0] = `1`
				exponent++
			}
		}
	}
	mut significant := rounded.bytestr()
	if general {
		significant = significant.trim_right('0')
		if significant.len == 0 { significant = '0' }
	} else if count > significant.len {
		significant += '0'.repeat(count - significant.len)
	}
	if general && exponent >= -4 && exponent < count {
		decimal_point := exponent + 1
		if decimal_point <= 0 {
			return sign + '0.' + '0'.repeat(-decimal_point) + significant
		}
		if decimal_point >= significant.len {
			return sign + significant + '0'.repeat(decimal_point - significant.len)
		}
		return sign + significant[..decimal_point] + '.' + significant[decimal_point..]
	}
	mantissa := if significant.len > 1 {
		significant[..1] + '.' + significant[1..]
	} else {
		significant
	}
	power := if exponent < 0 { -exponent } else { exponent }
	power_text := if power < 10 { '0' + power.str() } else { power.str() }
	return sign + mantissa + 'e' + (if exponent < 0 { '-' } else { '+' }) + power_text
}
