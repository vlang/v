module builtin

// Interpolations call these functions. A format holds the letter in the lowest byte, the flags
// below, the width in bits 16 to 31 and the precision in bits 32 to 47.
const format_left = u64(1) << 8
const format_zero = u64(1) << 9
const format_plus = u64(1) << 10
const format_precise = u64(1) << 11 // has a precision
const format_unsigned = u64(1) << 12
const format_single = u64(1) << 13 // the bits of an f32

fn zero_width(code rune) bool {
	return (code >= 0x300 && code <= 0x36f) || (code >= 0x1ab0 && code <= 0x1aff)
		|| (code >= 0x1dc0 && code <= 0x1dff) || (code >= 0x20d0 && code <= 0x20ff)
		|| (code >= 0xfe00 && code <= 0xfe0f) || (code >= 0xfe20 && code <= 0xfe2f)
		|| (code >= 0x1f3fb && code <= 0x1f3ff) || code == 0xe31
		|| (code >= 0xe34 && code <= 0xe3a) || (code >= 0xe47 && code <= 0xe4e)
}

fn double_width(code rune) bool {
	return (code >= 0x1100 && code <= 0x115f) || (code >= 0x2329 && code <= 0x232a)
		|| (code >= 0x2e80 && code <= 0xa4cf) || (code >= 0xac00 && code <= 0xd7a3)
		|| (code >= 0xf900 && code <= 0xfaff) || (code >= 0xfe10 && code <= 0xfe19)
		|| (code >= 0xfe30 && code <= 0xfe6f) || (code >= 0xff00 && code <= 0xff60)
		|| (code >= 0xffe0 && code <= 0xffe6) || (code >= 0x1f000 && code <= 0x1faff)
}

// display_width returns the number of terminal columns, as V uses it for the width of a format.
fn display_width(text string) int {
	mut width := 0
	mut join := false
	mut i := 0
	for i < text.len {
		first := text[i]
		mut more := 0
		if first >= 0xf0 && first < 0xf8 {
			more = 3
		} else if first >= 0xe0 && first < 0xf0 {
			more = 2
		} else if first >= 0xc0 && first < 0xe0 {
			more = 1
		}
		if i + more >= text.len {
			more = 0
		}
		mut code := rune(first)
		if more > 0 {
			code = rune(int(first) & (63 >> more))
			for j := 1; j <= more; j++ {
				code = rune((int(code) << 6) | (int(text[i + j]) & 63))
			}
		}
		i = i + more + 1
		if code == 0x200d {
			join = true
			continue
		}
		if zero_width(code) {
			continue
		}
		if join {
			join = false
			continue
		}
		width++
		if double_width(code) {
			width++
		}
	}
	return width
}

fn pad_text(text string, width int, left bool) string {
	used := display_width(text)
	if used >= width {
		return text
	}
	if left {
		return text + ' '.repeat(width - used)
	}
	return ' '.repeat(width - used) + text
}

fn pad_zeros(text string, width int) string {
	if text.len >= width {
		return text
	}
	zeros := '0'.repeat(width - text.len)
	if text.len > 0 && (text[0] == `-` || text[0] == `+`) {
		return text[..1] + zeros + text[1..]
	}
	return zeros + text
}

fn plus_sign(text string) string {
	if text[0] == `-` || text[0] == `+` {
		return text
	}
	return '+' + text
}

fn format_text(text string, format u64) string {
	return pad_text(text, int((format >> 16) & 65535), format & format_left != 0)
}

fn digits_text(value u64, base u64, upper bool) string {
	digits := if upper { '0123456789ABCDEF' } else { '0123456789abcdef' }
	mut left := value
	mut text := []u8{}
	for {
		text << digits[int(left % base)]
		left = left / base
		if left == 0 {
			break
		}
	}
	return text.reverse().bytestr()
}

fn format_integer(value u64, format u64) string {
	letter := u8(format & 255)
	width := int((format >> 16) & 65535)
	left := format & format_left != 0
	zero := format & format_zero != 0
	negative := format & format_unsigned == 0 && i64(value) < 0
	mut base := u64(10)
	if letter == `x` || letter == `X` {
		base = 16
	} else if letter == `o` {
		base = 8
	} else if letter == `b` {
		base = 2
	}
	mut text := digits_text(if negative { u64(0) - value } else { value }, base, letter == `X`)
	if negative {
		text = '-' + text
	}
	if format & format_plus != 0 {
		text = plus_sign(text)
	}
	if zero && !left {
		return pad_zeros(text, width)
	}
	if zero && base == 10 && format & format_plus == 0 {
		if text.len >= width {
			return text
		}
		return text + '0'.repeat(width - text.len)
	}
	return pad_text(text, width, left)
}

// scaled_digits returns the digits of mantissa * 2^exponent * 10^max(-exponent, 0).
fn scaled_digits(mantissa u64, exponent int) string {
	mut limbs := [90]u64{}
	mut count := 0
	mut rest := mantissa
	for rest > 0 {
		limbs[count] = rest % 1000000000
		count++
		rest = rest / 1000000000
	}
	mut remaining := if exponent < 0 { -exponent } else { exponent }
	most := if exponent < 0 { 12 } else { 29 }
	factor := if exponent < 0 { u64(5) } else { u64(2) }
	for remaining > 0 {
		chunk := if remaining > most { most } else { remaining }
		mut multiplier := u64(1)
		for _ in 0 .. chunk {
			multiplier = multiplier * factor
		}
		mut carry := u64(0)
		for i in 0 .. count {
			product := limbs[i] * multiplier + carry
			limbs[i] = product % 1000000000
			carry = product / 1000000000
		}
		if carry > 0 {
			limbs[count] = carry
			count++
		}
		remaining = remaining - chunk
	}
	mut parts := []string{}
	for i := count - 1; i >= 0; i-- {
		part := digits_text(limbs[i], 10, false)
		parts << if i == count - 1 { part } else { pad_zeros(part, 9) }
	}
	return parts.join('')
}

// A decimal is 0.digits * 10^point.
struct Decimal {
	digits string
	point  int
}

fn new_decimal(digits string, point int) Decimal {
	trimmed := digits.trim_left('0')
	start := point - (digits.len - trimmed.len)
	return Decimal{trimmed.trim_right('0'), start}
}

fn increment_digits(digits string) string {
	mut bytes := digits.bytes()
	for i := bytes.len - 1; i >= 0; i-- {
		if bytes[i] != `9` {
			bytes[i] = bytes[i] + 1
			return bytes.bytestr()
		}
		bytes[i] = `0`
	}
	return '1' + bytes.bytestr()
}

// round_digits keeps some digits of a decimal. A tie rounds to an even digit or up.
fn round_digits(value Decimal, keep int, even bool) Decimal {
	if keep >= value.digits.len {
		return value
	}
	if keep < 0 {
		return Decimal{'', value.point}
	}
	rest := value.digits[keep..]
	kept := value.digits[..keep]
	odd := keep > 0 && kept[keep - 1] & 1 == 1
	if rest[0] < `5` || (even && rest == '5' && !odd) {
		return new_decimal(kept, value.point)
	}
	next := increment_digits(kept)
	return new_decimal(next, value.point + next.len - keep)
}

// shortest_decimal returns the closest of the shortest decimals that read back as the number.
fn shortest_decimal(mantissa u64, exponent int, narrow bool) Decimal {
	even := mantissa & 1 == 0
	scale := exponent - 2
	above := scaled_digits(mantissa * 4 + 2, scale)
	value := pad_zeros(scaled_digits(mantissa * 4, scale), above.len)
	below := pad_zeros(scaled_digits(mantissa * 4 - if narrow { u64(1) } else { u64(2) }, scale),
		above.len)
	point := above.len + if scale < 0 { scale } else { 0 }
	for n := 1; n < above.len; n++ {
		zeros := '0'.repeat(above.len - n)
		down := value[..n]
		up := increment_digits(down)
		down_text := down + zeros
		up_text := up + zeros
		down_fits := down_text > below || (even && down_text == below)
		up_fits := up.len == n && (up_text < above || (even && up_text == above))
		if down_fits && up_fits {
			half := '5' + '0'.repeat(above.len - n - 1)
			rest := value[n..]
			if rest < half || (rest == half && down[n - 1] & 1 == 0) {
				return new_decimal(down, point)
			}
			return new_decimal(up, point)
		}
		if down_fits {
			return new_decimal(down, point)
		}
		if up_fits {
			return new_decimal(up, point)
		}
	}
	return new_decimal(value, point)
}

fn fixed_text(value Decimal, precision int) string {
	mut whole := '0'
	mut digits := value.digits
	if value.point > 0 {
		digits = digits + '0'.repeat(value.point)
		whole = digits[..value.point]
		digits = digits[value.point..]
	} else {
		digits = '0'.repeat(-value.point) + digits
	}
	if precision == 0 {
		return whole
	}
	return whole + '.' + (digits + '0'.repeat(precision))[..precision]
}

fn exponent_text(value Decimal, precision int) string {
	exponent := if value.digits.len == 0 { 0 } else { value.point - 1 }
	digits := value.digits + '0'.repeat(precision + 1)
	mut text := digits[..1]
	if precision > 0 {
		text = text + '.' + digits[1..precision + 1]
	}
	size := digits_text(u64(if exponent < 0 { -exponent } else { exponent }), 10, false)
	return text + if exponent < 0 { 'e-' } else { 'e+' } + pad_zeros(size, 2)
}

fn without_zeros(text string) string {
	end := text.index('e') or { text.len }
	if !text.contains('.') {
		return text
	}
	return text[..end].trim_right('0').trim_right('.') + text[end..]
}

// plain_float returns the shortest text of a number, with an exponent if it is small or large.
fn plain_float(value Decimal) string {
	digits := value.digits.len
	if digits == 0 {
		return '0.0'
	}
	if value.point > -4 && value.point <= 6 {
		return fixed_text(value, if digits > value.point { digits - value.point } else { 1 })
	}
	return exponent_text(value, digits - 1)
}

fn general_float(exact Decimal, precision int) string {
	digits := if precision == 0 { 1 } else { precision }
	value := round_digits(exact, digits, true)
	exponent := if value.digits.len == 0 { 0 } else { value.point - 1 }
	if exponent >= -4 && exponent < digits {
		return without_zeros(fixed_text(value, digits - 1 - exponent))
	}
	return without_zeros(exponent_text(value, digits - 1))
}

fn format_float(bits u64, format u64) string {
	letter := u8(format & 255)
	lower := letter | 32
	left := format & format_left != 0
	zero := format & format_zero != 0
	single := format & format_single != 0
	precise := format & format_precise != 0
	width := int((format >> 16) & 65535)
	precision := if precise { int((format >> 32) & 65535) } else { 6 }
	size := if single { 23 } else { 52 }
	most := if single { 255 } else { 2047 }
	fraction := bits & ((u64(1) << size) - 1)
	power := int(bits >> size) & most
	negative := (bits >> (if single { 31 } else { 63 })) & 1 == 1
	finite := power != most
	mut text := ''
	if !finite {
		text = if fraction != 0 {
			'nan'
		} else if lower != `e` && (lower != `g` || !precise) && !negative {
			'+inf'
		} else {
			'inf'
		}
	} else {
		mantissa := if power == 0 { fraction } else { fraction | (u64(1) << size) }
		exponent := (if power == 0 { 1 } else { power }) - (if single { 150 } else { 1075 })
		mut exact := Decimal{}
		mut shortest := Decimal{}
		if mantissa != 0 {
			digits := scaled_digits(mantissa, exponent)
			exact = new_decimal(digits, digits.len + if exponent < 0 { exponent } else { 0 })
			shortest = shortest_decimal(mantissa, exponent, fraction == 0 && power > 1)
		}
		if letter == 0 && !precise {
			text = plain_float(shortest)
		} else if lower == `g` {
			text = if precise { general_float(exact, precision) } else { plain_float(shortest) }
		} else if lower == `e` || (letter == 0 && mantissa != 0
			&& (exact.point < -4 || exact.point > 6
				|| (exact.point == 6 && exact.digits >= '999999'))) {
			decimals := if letter != 0 {
				precision
			} else if precision > 0 {
				precision - 1
			} else {
				0
			}
			text = exponent_text(round_digits(exact, decimals + 1, true), decimals)
		} else {
			mut value := shortest
			if value.digits.len - value.point > precision {
				value = round_digits(exact, exact.point + precision, false)
			}
			text = fixed_text(value, precision)
		}
		if letter == 0 && precise {
			text = if mantissa == 0 { '0' } else { without_zeros(text) }
		}
	}
	signs_nan := lower == `e` || (lower == `g` && precise)
	if negative && (if finite {
		lower != `g` || precise || bits << (if single { 33 } else { 1 }) != 0
	} else {
		fraction == 0 || signs_nan
	}) {
		text = '-' + text
	}
	if letter >= `A` && letter <= `Z` {
		text = text.to_upper()
	}
	if format & format_plus != 0 {
		text = plus_sign(text)
	}
	if zero && !left && finite && (precise || format & format_plus != 0) && lower != `e`
		&& lower != `g` {
		return pad_zeros(text, width)
	}
	if width == 0 || (zero && !precise && format & format_plus == 0 && lower != `e`) {
		return text
	}
	return pad_text(text, width, left)
}

fn u8_hex(value u8) string {
	return pad_zeros(digits_text(u64(value), 16, false), 2)
}

fn u8_hex_full(value u8) string {
	return pad_zeros(digits_text(u64(value), 16, false), 2)
}

fn i8_hex(value i8) string {
	return pad_zeros(digits_text(u64(value) & 255, 16, false), 2)
}

fn i8_hex_full(value i8) string {
	return pad_zeros(digits_text(u64(value) & 255, 16, false), 2)
}

fn u16_hex(value u16) string {
	return digits_text(u64(value), 16, false)
}

fn u16_hex_full(value u16) string {
	return pad_zeros(digits_text(u64(value), 16, false), 4)
}

fn i16_hex(value i16) string {
	return digits_text(u64(value) & 65535, 16, false)
}

fn i16_hex_full(value i16) string {
	return pad_zeros(digits_text(u64(value) & 65535, 16, false), 4)
}

fn u32_hex(value u32) string {
	return digits_text(u64(value), 16, false)
}

fn u32_hex_full(value u32) string {
	return pad_zeros(digits_text(u64(value), 16, false), 8)
}

fn i32_hex(value i32) string {
	return digits_text(u64(value) & 4294967295, 16, false)
}

fn i32_hex_full(value i32) string {
	return pad_zeros(digits_text(u64(value) & 4294967295, 16, false), 8)
}

fn u64_hex(value u64) string {
	return digits_text(u64(value), 16, false)
}

fn u64_hex_full(value u64) string {
	return pad_zeros(digits_text(u64(value), 16, false), 16)
}

fn i64_hex(value i64) string {
	return digits_text(u64(value), 16, false)
}

fn i64_hex_full(value i64) string {
	return pad_zeros(digits_text(u64(value), 16, false), 16)
}

fn int_hex(value int) string {
	wide := value < -2147483648 || value > 4294967295
	return digits_text(if wide { u64(value) } else { u64(value) & 4294967295 }, 16, false)
}

fn int_hex2(value int) string {
	return '0x' + int_hex(value)
}

fn int_hex_full(value int) string {
	return pad_zeros(digits_text(u64(value) & 4294967295, 16, false), 8)
}

fn rune_hex(value rune) string {
	return digits_text(u64(value), 16, false)
}

fn u8_ascii_str(value u8) string {
	return [value].bytestr()
}

fn string_reverse(text string) string {
	return text.bytes().reverse().bytestr()
}

union FloatBits {
mut:
	value f64
	bits  u64
}

fn float_digit(text string, i int) bool {
	if text[i] == `_` {
		return i > 0 && i + 1 < text.len && text[i - 1].is_digit() && text[i + 1].is_digit()
	}
	return text[i].is_digit()
}

// decimal_before tells if a positive decimal is less than mantissa * 2^exponent.
fn decimal_before(value Decimal, mantissa u64, exponent int) bool {
	digits := scaled_digits(mantissa, exponent)
	other := new_decimal(digits, digits.len + if exponent < 0 { exponent } else { 0 })
	if value.point != other.point {
		return value.point < other.point
	}
	return value.digits < other.digits
}

// nearest_bits returns the bits of the closest f64, and the even one of two.
fn nearest_bits(value Decimal) u64 {
	infinite := u64(2047) << 52
	if value.digits.len == 0 || value.point < -330 {
		return 0
	}
	if value.point > 310 {
		return infinite
	}
	// Find the last number whose upper neighbour is not closer.
	mut low := u64(0)
	mut high := infinite
	for low < high {
		middle := low + (high - low) / 2
		power := int(middle >> 52)
		fraction := middle & ((u64(1) << 52) - 1)
		mantissa := if power == 0 { fraction } else { fraction | (u64(1) << 52) }
		exponent := (if power == 0 { 1 } else { power }) - 1075
		half := mantissa * 2 + 1
		before := decimal_before(value, half, exponent - 1)
		digits := scaled_digits(half, exponent - 1)
		tie := !before && value == new_decimal(digits, digits.len + if exponent < 1 {
			exponent - 1
		} else {
			0
		})
		if before || (tie && middle & 1 == 0) {
			high = middle
		} else {
			low = middle + 1
		}
	}
	return low
}

// string_f64 returns zero for text that does not start with a number, and ignores what follows one.
fn string_f64(text string) f64 {
	mut result := FloatBits{}
	if text.len == 0 {
		return 0.0
	}
	negative := text[0] == `-`
	mut i := if negative || text[0] == `+` { 1 } else { 0 }
	name := text[i..].to_lower()
	if name == 'inf' || name == 'infinity' {
		result.bits = if negative { u64(4095) << 52 } else { u64(2047) << 52 }
		return unsafe { result.value }
	}
	if name == 'nan' && i == 0 {
		result.bits = u64(0x7ff8000000000000)
		return unsafe { result.value }
	}
	mut digits := ''
	mut point := 0
	mut seen := false
	mut start := i
	for i < text.len && float_digit(text, i) {
		seen = true
		i++
	}
	digits = text[start..i].replace('_', '')
	point = digits.len
	if i < text.len && text[i] == `.` {
		i++
		start = i
		for i < text.len && float_digit(text, i) {
			seen = true
			i++
		}
		digits = digits + text[start..i].replace('_', '')
	}
	if !seen {
		return 0.0
	}
	if i < text.len && (text[i] == `e` || text[i] == `E`) {
		i++
		below := i < text.len && text[i] == `-`
		if i < text.len && (text[i] == `-` || text[i] == `+`) {
			i++
		}
		mut exponent := 0
		start = i
		for i < text.len && float_digit(text, i) {
			if text[i] != `_` && exponent < 100000000 {
				exponent = exponent * 10 + int(text[i] - `0`)
			}
			i++
		}
		if i == start {
			return 0.0
		}
		point = point + if below { -exponent } else { exponent }
	}
	value := new_decimal(digits, point)
	scale := value.point - value.digits.len
	if value.digits.len <= 15 && scale >= -22 && scale <= 22 {
		// The digits and the power of ten are exact numbers.
		mut power := 1.0
		for _ in 0 .. if scale < 0 { -scale } else { scale } {
			power = power * 10.0
		}
		number := f64(value.digits.i64())
		exact := if scale < 0 { number / power } else { number * power }
		return if negative { -exact } else { exact }
	}
	result.bits = nearest_bits(value) | if negative { u64(1) << 63 } else { u64(0) }
	return unsafe { result.value }
}

fn string_f32(text string) f32 {
	return f32(string_f64(text))
}

fn string_parse_uint(text string, base int, size int) !u64 {
	value, err := parse_digits(text, base, size)
	if err == 1 {
		return error('common_parse_uint: wrong base ${base} for ${text}')
	}
	if err == 2 {
		return error('common_parse_uint: wrong bit size ${size} for ${text}')
	}
	if err == 3 {
		return error('common_parse_uint: integer overflow ${text}')
	}
	// Only base 0 permits underscores.
	if err != 0 || (base != 0 && text.contains('_')) {
		return error('common_parse_uint: syntax error ${text}')
	}
	return value
}

fn string_parse_int(text string, base int, size int) !i64 {
	if text == '' {
		return error('common_parse_int: syntax error ')
	}
	bits := if size == 0 { 64 } else { size }
	negative := text[0] == `-`
	digits := if negative || text[0] == `+` { text[1..] } else { text }
	value, err := parse_digits(digits, base, bits)
	if err == 2 {
		return error('common_parse_uint: wrong bit size ${size} for ${digits}')
	}
	if err == 3 {
		return error('common_parse_uint: integer overflow ${digits}')
	}
	if err != 0 {
		return error('common_parse_uint: syntax error ${digits}')
	}
	if base != 0 && text.contains('_') {
		return error('common_parse_uint: syntax error ${text}')
	}
	limit := u64(1) << u64(bits - 1)
	if value == 0 {
		return 0
	}
	if !negative && value >= limit {
		return i64(limit - 1)
	}
	if negative && value > limit {
		return -i64(limit)
	}
	return if negative { -i64(value) } else { i64(value) }
}

// parse_digits also returns 1 for a wrong base, 2 for a wrong size, 3 if the value is too large
// and 4 for other text.
fn parse_digits(text string, wanted int, size int) (u64, int) {
	if text == '' {
		return u64(0), 4
	}
	mut base := wanted
	mut start := 0
	if base == 0 {
		base = 10
		if text[0] == `0` {
			base = 8
			if text.len >= 3 {
				letter := text[1] | 32
				if letter == `b` {
					base = 2
					start = 2
				} else if letter == `o` {
					start = 2
				} else if letter == `x` {
					base = 16
					start = 2
				}
				if start == 2 && text[2] == `_` {
					start = 3
				}
			}
		}
	}
	bits := if size == 0 { 64 } else { size }
	if bits < 0 || bits > 64 {
		return u64(0), 2
	}
	if start == text.len || base < 1 {
		return u64(0), 4
	}
	limit := if bits == 64 { u64(0) - 1 } else { (u64(1) << u64(bits)) - 1 }
	mut value := u64(0)
	for i in start .. text.len {
		letter := text[i]
		if letter == `_` {
			if i == start || i >= text.len - 1 || text[i - 1] == `_` || text[i + 1] == `_` {
				return u64(0), 4
			}
			continue
		}
		mut digit := 1000
		if letter.is_digit() {
			digit = int(letter) - 48
		} else if letter.is_letter() {
			digit = int(letter | 32) - 87
		}
		if digit >= base {
			return value, 4
		}
		if value > limit / u64(base) || value * u64(base) > limit - u64(digit) {
			return limit, 3
		}
		value = value * u64(base) + u64(digit)
	}
	return value, 0
}

// variable_width adds a width, where a negative one aligns to the left, and a precision to a format.
fn variable_width(format u64, width int, precision int) u64 {
	size := if width < 0 { -width } else { width }
	left := if width < 0 { format_left } else { u64(0) }
	return format | left | ((u64(size) & 65535) << 16) | ((u64(precision) & 65535) << 32)
}

// utf8_str_visible_length returns the number of columns of a text in a terminal.
pub fn utf8_str_visible_length(s string) int {
	return display_width(s)
}
