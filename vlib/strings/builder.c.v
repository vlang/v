// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module strings

// strings.Builder is used to efficiently append many strings to a large
// dynamically growing buffer, then use the resulting large string. Using
// a string builder is much better for performance/memory usage than doing
// constantly string concatenation.
pub type Builder = []u8

// new_builder returns a new string builder, with an initial capacity of `initial_size`.
pub fn new_builder(initial_size int) Builder {
	mut res := Builder([]u8{cap: initial_size})
	unsafe { res.flags.set(.noslices) }
	return res
}

// reuse_as_plain_u8_array allows using the Builder instance as a plain []u8 return value.
// It is useful, when you have accumulated data in the builder, that you want to
// pass/access as []u8 later, without copying or freeing the buffer.
// NB: you *should NOT use* the string builder instance after calling this method.
// Use only the return value after calling this method.
@[unsafe]
pub fn (mut b Builder) reuse_as_plain_u8_array() []u8 {
	unsafe { b.flags.clear(.noslices) }
	return *b
}

// write_ptr appends `len` bytes from `ptr` to the accumulated buffer.
@[inline; unsafe]
pub fn (mut b Builder) write_ptr(ptr &u8, len int) {
	if _unlikely_(len <= 0 || ptr == unsafe { nil }) {
		return
	}
	if _likely_(len <= b.cap - b.len && !b.flags.has(.is_slice)) {
		if len == 1 {
			unsafe {
				(&u8(b.data))[b.len] = *ptr
				b.len++
			}
			return
		}
		// The source may borrow the builder's buffer, including unused capacity.
		unsafe {
			dst := &u8(b.data) + b.len
			if !builder_borrowed_ranges_overlap(u64(ptr), u64(len), u64(dst), u64(len)) {
				vmemcpy(dst, ptr, len)
			} else {
				vmemmove(dst, ptr, len)
			}
			b.len += len
		}
		return
	}
	unsafe { b.push_many(ptr, len) }
}

// write_rune appends a single rune to the accumulated buffer.
// An invalid rune (a surrogate half in 0xD800..0xDFFF, or a value above 0x10FFFF)
// is written as U+FFFD, the replacement character.
@[manualfree]
pub fn (mut b Builder) write_rune(r rune) {
	mut buffer := [5]u8{}
	res := unsafe { utf32_to_str_no_malloc(u32(r), mut &buffer[0]) }
	unsafe { b.push_many(res.str, res.len) }
}

// write_runes appends all the given runes to the accumulated buffer.
// An invalid rune is written as U+FFFD, see `write_rune`.
pub fn (mut b Builder) write_runes(runes []rune) {
	mut buffer := [5]u8{}
	for r in runes {
		res := unsafe { utf32_to_str_no_malloc(u32(r), mut &buffer[0]) }
		unsafe { b.push_many(res.str, res.len) }
	}
}

// write_u8 appends a single `data` byte to the accumulated buffer
@[inline]
pub fn (mut b Builder) write_u8(data u8) {
	if _likely_(b.len < b.cap && !b.flags.has(.is_slice)) {
		unsafe {
			(&u8(b.data))[b.len] = data
			b.len++
		}
		return
	}
	b << data
}

// write_byte appends a single `data` byte to the accumulated buffer
@[inline]
pub fn (mut b Builder) write_byte(data u8) {
	if _likely_(b.len < b.cap && !b.flags.has(.is_slice)) {
		unsafe {
			(&u8(b.data))[b.len] = data
			b.len++
		}
		return
	}
	b << data
}

// write_decimal appends a decimal representation of `n` without dynamic allocation.
// The higher order digits come first, i.e. 6123 will be written
// with the digit `6` first, then `1`, then `2` and `3` last.
pub fn (mut b Builder) write_decimal(n i64) {
	if n == 0 {
		b.write_u8(0x30)
		return
	}
	mut mag := u64(n)
	if n < 0 {
		b.write_u8(`-`)
		// Wrapping unsigned negation yields the correct magnitude even for `min_i64`,
		// whose absolute value does not fit in an i64, so this stays allocation-free for
		// every input without a special case for the signed 64-bit minimum.
		mag = u64(0) - mag
	}
	b.write_u_decimal(mag)
}

// write_u_decimal appends a decimal representation of the unsigned number `n` into the
// builder `b`, without dynamic allocation. Unlike `write_decimal`, it covers the entire
// `u64` range (values above `max_i64`). The higher order digits come first, i.e. 6123
// will be written with the digit `6` first, then `1`, then `2` and `3` last.
@[direct_array_access]
pub fn (mut b Builder) write_u_decimal(n u64) {
	if n == 0 {
		b.write_u8(0x30)
		return
	}

	mut buf := [20]u8{} // max_u64 == 18446744073709551615, i.e. 20 digits
	mut x := n
	mut i := 19
	for x != 0 {
		nextx := x / 10
		r := x % 10
		buf[i] = u8(r) + 0x30
		x = nextx
		i--
	}
	unsafe { b.write_ptr(&buf[i + 1], 19 - i) }
}

// write implements the io.Writer interface, that is why it returns how many bytes were written to the string builder.
pub fn (mut b Builder) write(data []u8) !int {
	if data.len == 0 {
		return 0
	}
	unsafe { b.push_many(data.data, data.len) }
	return data.len
}

// drain_builder writes all of the `other` builder content, then re-initialises
// `other`, so that the `other` strings builder is ready to receive new content.
@[manualfree]
pub fn (mut b Builder) drain_builder(mut other Builder, other_new_cap int) {
	if other.len > 0 {
		b << *other
	}
	unsafe { other.free() }
	other = new_builder(other_new_cap)
}

// swap exchanges the contents, capacity and storage metadata of two builders
// without allocating or copying bytes. Both builders remain usable.
// Swapping a builder with itself does nothing.
@[inline; manualfree]
pub fn (mut b Builder) swap(mut other Builder) {
	// Use a raw stack header so autofree does not clone either allocation.
	mut tmp := array{}
	unsafe {
		vmemcpy(&tmp, &b, int(sizeof(Builder)))
		vmemmove(&b, &other, int(sizeof(Builder)))
		vmemcpy(&other, &tmp, int(sizeof(Builder)))
	}
}

// transfer_to appends all of b's contents to target, leaving b empty and reusable.
// An independent empty target exchanges storage with b without copying bytes.
// Otherwise, target appends the bytes and b is cleared, retaining its capacity
// unless it shares storage with slices. Aliased buffers detach before transfer.
// Transferring a builder to itself does nothing.
@[manualfree]
pub fn (mut b Builder) transfer_to(mut target Builder) {
	if voidptr(&b) == voidptr(&target) || b.len == 0 {
		return
	}
	// Compare allocation starts, including slices and buffers advanced by drop().
	shared_storage := target.data != unsafe { nil }
		&& unsafe { &u8(b.data) - b.offset == &u8(target.data) - target.offset }
	if target.len == 0 {
		if shared_storage {
			// Do not give b an empty alias that could overwrite the transferred bytes.
			target = new_builder(0)
		}
		b.swap(mut target)
		return
	}
	// Detach the target before growth can invalidate an aliased source.
	if shared_storage {
		target = target.clone()
		// The clone owns independent storage, so growth can free its old buffer.
		unsafe { target.flags.set(.noslices) }
	}
	// The source stays alive until the synchronous append has finished.
	unsafe { target.write_ptr(b.data, b.len) }
	b.clear()
}

// byte_at returns a byte, located at a given index `i`.
// It panics, if `i` is negative or there are not enough bytes in the strings builder yet.
@[inline]
pub fn (b &Builder) byte_at(n int) u8 {
	if n < 0 || n >= b.len {
		panic('strings.Builder.byte_at: index ${n} out of range [0..${b.len})')
	}
	return unsafe { (&[]u8(b))[n] }
}

// write_string appends the string `s` to the buffer.
@[inline]
pub fn (mut b Builder) write_string(s string) {
	unsafe { b.write_ptr(s.str, s.len) }
}

// try_write_string appends the string `s` to the buffer, but only when the
// buffer already has enough spare capacity. It never allocates: it returns
// false and leaves the buffer unchanged when `s` does not fit, or when the
// builder is a slice sharing its spare capacity with another array.
@[inline]
pub fn (mut b Builder) try_write_string(s string) bool {
	return b.try_write_ptr(s.str, s.len)
}

// try_write appends the bytes of `data` to the buffer, but only when the
// buffer already has enough spare capacity. It never allocates: it returns
// false and leaves the buffer unchanged when `data` does not fit, or when the
// builder is a slice sharing its spare capacity with another array.
@[inline]
pub fn (mut b Builder) try_write(data []u8) bool {
	return b.try_write_ptr(data.data, data.len)
}

// try_write_ptr appends `len` bytes from `ptr`, but only within the existing
// capacity of the buffer. It never grows the buffer.
@[inline]
fn (mut b Builder) try_write_ptr(ptr &u8, len int) bool {
	if len <= 0 {
		return true
	}
	if ptr == unsafe { nil } || len > b.cap - b.len || b.flags.has(.is_slice) {
		return false
	}
	// The source may borrow the builder's buffer, including unused capacity.
	unsafe {
		vmemmove(&u8(b.data) + b.len, ptr, len)
		b.len += len
	}
	return true
}

// write_string_borrowed is an immediate compiler-only consumer of a checked view.
// Neither the buffer nor the receiver header may overlap the borrowed bytes:
// growth can free the buffer, and updating the header can change the source.
@[inline; manualfree]
fn (mut b Builder) write_string_borrowed(s string) {
	if s.len == 0 { return }
	source := unsafe { u64(s.str) }
	header := unsafe { u64(voidptr(&b)) }
	buffer := unsafe { u64(b.data) } - u64(b.offset)
	buffer_size := u64(b.offset) + u64(b.cap)
	if builder_borrowed_ranges_overlap(source, u64(s.len), header, u64(sizeof(Builder)))
		|| (b.data != unsafe { nil }
			&& builder_borrowed_ranges_overlap(source, u64(s.len), buffer, buffer_size)) {
		cloned_source := s.clone()
		b.write_string(cloned_source)
		unsafe { cloned_source.free() }
		return
	}
	b.write_string(s)
}

@[inline]
fn builder_borrowed_ranges_overlap(a u64, a_len u64, b u64, b_len u64) bool {
	if a_len == 0 || b_len == 0 { return false }
	// Subtract addresses instead of adding lengths, avoiding end-address overflow.
	return if a <= b { b - a < a_len } else { a - b < b_len }
}

// write_string2 appends the strings `s1` and `s2` to the buffer.
@[inline]
pub fn (mut b Builder) write_string2(s1 string, s2 string) {
	if s1.len != 0 {
		unsafe { b.push_many(s1.str, s1.len) }
	}
	if s2.len != 0 {
		unsafe { b.push_many(s2.str, s2.len) }
	}
}

// go_back discards the last `n` bytes from the buffer.
// `n` is clamped to the buffer: when it is larger than the length of the buffer,
// the whole buffer is discarded. A negative or zero `n` does nothing.
pub fn (mut b Builder) go_back(n int) {
	if n <= 0 {
		return
	}
	mut new_len := 0
	if n < b.len {
		new_len = b.len - n
	}
	b.trim(new_len)
}

// spart returns a copy of the `n` bytes of the buffer, that start at `start_pos`, as a string.
// The requested range is clamped to the buffer: only the bytes of it that exist are
// returned. The result is shorter than `n` (or empty), when the range reaches outside
// of the buffer, and it is empty, when `n` is negative or zero.
@[inline]
pub fn (b &Builder) spart(start_pos int, n int) string {
	if n <= 0 {
		return ''
	}
	mut start := start_pos
	mut count := n
	if start < 0 {
		// The bytes before the start of the buffer do not exist.
		// `count` is positive here, so adding the negative `start` can not overflow.
		count += start
		start = 0
	}
	// `start` is not negative here, so the subtraction can not overflow.
	available := b.len - start
	if count > available {
		count = available
	}
	if count <= 0 {
		return ''
	}
	unsafe {
		mut x := malloc_noscan(count + 1)
		vmemcpy(x, &u8(b.data) + start, count)
		x[count] = 0
		return tos(x, count)
	}
}

// cut_last cuts the last `n` bytes from the buffer and returns them.
// `n` is clamped to the buffer: when it is larger than the length of the buffer,
// the whole buffer is cut and returned. A negative or zero `n` cuts nothing,
// and returns an empty string.
pub fn (mut b Builder) cut_last(n int) string {
	mut count := n
	if count > b.len {
		count = b.len
	}
	if count <= 0 {
		return ''
	}
	cut_pos := b.len - count
	res := b.spart(cut_pos, count)
	b.trim(cut_pos)
	return res
}

// cut_to cuts the string after `pos` and returns it.
// if `pos` is superior to builder length, returns an empty string
// and cancel further operations
// A negative `pos` is treated as 0: the whole buffer is cut and returned.
pub fn (mut b Builder) cut_to(pos int) string {
	if pos > b.len {
		return ''
	}
	mut n := b.len
	if pos > 0 {
		n -= pos
	}
	return b.cut_last(n)
}

// go_back_to resets the buffer to the given position `pos`.
// Note: pos should be < than the existing buffer length.
// A `pos` that is larger than the length of the buffer does nothing.
// A negative `pos` is treated as 0: the buffer is emptied.
pub fn (mut b Builder) go_back_to(pos int) {
	mut new_len := pos
	if new_len < 0 {
		new_len = 0
	}
	b.trim(new_len)
}

// writeln appends the string `s`, and then a newline character.
@[inline]
pub fn (mut b Builder) writeln(s string) {
	if _likely_(s.len < b.cap - b.len && !b.flags.has(.is_slice)) {
		unsafe {
			dst := &u8(b.data) + b.len
			if s.len > 0 {
				vmemmove(dst, s.str, s.len)
			}
			dst[s.len] = `\n`
			b.len += s.len + 1
		}
		return
	}
	if s.len > 0 {
		unsafe { b.push_many(s.str, s.len) }
	}
	b << u8(`\n`)
}

// writeln2 appends two strings: `s1` + `\n`, and `s2` + `\n`, to the buffer.
@[inline]
pub fn (mut b Builder) writeln2(s1 string, s2 string) {
	if s1 != '' {
		unsafe { b.push_many(s1.str, s1.len) }
	}
	b << u8(`\n`)
	if s2 != '' {
		unsafe { b.push_many(s2.str, s2.len) }
	}
	b << u8(`\n`)
}

// last_n(5) returns 'world'
// buf == 'hello world'
pub fn (b &Builder) last_n(n int) string {
	if n > b.len {
		return ''
	}
	return b.spart(b.len - n, n)
}

// after(6) returns 'world'
// buf == 'hello world'
pub fn (b &Builder) after(n int) string {
	if n >= b.len {
		return ''
	}
	return b.spart(n, b.len - n)
}

// str returns a copy of all of the accumulated buffer content.
// Note: after a call to b.str(), the builder b will be empty, and could be used again.
// The returned string *owns* its own separate copy of the accumulated data that was in
// the string builder, before the .str() call.
pub fn (mut b Builder) str() string {
	b << u8(0)
	bcopy := unsafe { &u8(memdup_noscan(b.data, b.len)) }
	s := unsafe { bcopy.vstring_with_len(b.len - 1) }
	b.clear()
	return s
}

// str_and_free copies the accumulated bytes into a string and resets the builder
// to zero capacity. An owning builder releases its backing storage. A borrowed
// slice leaves its parent's storage intact.
// Safety: when freeing owned storage, no other live views may refer to it.
@[manualfree; unsafe]
pub fn (mut b Builder) str_and_free() string {
	s := if b.len == 0 { '' } else { b.bytestr() }
	// The caller guarantees exclusive ownership of any buffer being released.
	unsafe { b.free() }
	b = new_builder(0)
	return s
}

// ensure_cap ensures that the buffer has enough space for at least `n` bytes by growing the buffer if necessary.
pub fn (mut b Builder) ensure_cap(n int) {
	// Work through the underlying array pointer, instead of taking a pointer
	// cast to the alias receiver. This keeps self-hosted builds from generating
	// an invalid `&b` cast in C.
	mut arr := unsafe { &[]u8(b) }
	arr.ensure_cap(n)
}

// grow_len grows the length of the buffer by `n` bytes if necessary
@[unsafe]
pub fn (mut b Builder) grow_len(n int) {
	if n <= 0 {
		return
	}

	new_len := b.len + n
	b.ensure_cap(new_len)
	unsafe {
		b.len = new_len
	}
}

// free frees the memory block, used for the buffer.
// Note: do not use the builder, after a call to free().
@[unsafe]
pub fn (mut b Builder) free() {
	if b.data != 0 {
		mut arr := unsafe { &[]u8(b) }
		unsafe { arr.free() }
	}
}

// write_repeated_rune appends multiple copies of the same rune to the accumulated buffer.
// An invalid rune is written as U+FFFD, see `write_rune`.
@[direct_array_access]
pub fn (mut b Builder) write_repeated_rune(r rune, count int) {
	if count <= 0 {
		return
	}

	// Convert rune to UTF-8 bytes once
	mut buffer := [5]u8{}
	res := unsafe { utf32_to_str_no_malloc(u32(r), mut &buffer[0]) }

	if res.len == 1 {
		if count > max_int - 1 - b.len {
			panic('strings.Builder.write_repeated_rune(): result is too large')
		}
		b.ensure_cap(b.len + count)
		unsafe {
			vmemset(&u8(b.data) + b.len, buffer[0], count)
			b.len += count
		}
		return
	} else {
		if count > (max_int - 1 - b.len) / res.len {
			panic('strings.Builder.write_repeated_rune(): result is too large')
		}
		total_needed := count * res.len
		b.ensure_cap(b.len + total_needed)

		mut dest := unsafe { &u8(b.data) + b.len }
		for _ in 0 .. count {
			unsafe {
				vmemcpy(dest, res.str, res.len)
				dest += res.len
			}
		}
		unsafe {
			b.len += total_needed
		}
	}
}

// IndentParam holds configuration parameters for the indent() function
@[params]
pub struct IndentParam {
pub mut:
	block_start    rune = `{` // Character that starts a new block (+ indent)
	block_end      rune = `}` // Character that ends a new block (- indent)
	indent_char    rune = ` ` // Character used for indentation (space or tab)
	indent_count   int  = 4   // Number of indent_char per indentation level
	starting_level int // Initial indentation level (0 = no initial indent)
}

// IndentState represents the current parsing state of the indent() function
enum IndentState {
	normal    // Normal state, processing regular characters
	in_string // Inside a string literal, ignoring formatting characters
}

// is_indent_word_rune reports whether `r` is an ASCII letter, a digit or an underscore.
fn is_indent_word_rune(r rune) bool {
	return r < 128 && (u8(r).is_alnum() || r == `_`)
}

// is_apostrophe_in_word reports whether the single quote at `runes[pos]` continues a word,
// as in `don't`. It is false after a whole word that is a string literal prefix: r, c, b, j or js.
fn is_apostrophe_in_word(runes []rune, pos int) bool {
	if pos == 0 || !is_indent_word_rune(runes[pos - 1]) {
		return false
	}
	last := runes[pos - 1]
	if pos == 1 || !is_indent_word_rune(runes[pos - 2]) {
		return last !in [`r`, `c`, `b`, `j`]
	}
	is_js := last == `s` && runes[pos - 2] == `j`
		&& (pos == 2 || !is_indent_word_rune(runes[pos - 3]))
	return !is_js
}

// indent formats a string by applying structured indentation based on block delimiters.
// It processes the input string `s` and writes the formatted output to the `Builder` `b`.
// The function preserves content inside string literals (both single and double quotes) and
// configures indentation behavior through the `param` structure.
//
// Key behaviors:
// 1. Removes existing indentation at the beginning of lines.
// 2. Applies new indentation based on block nesting levels.
// 3. Ignores block delimiters and formatting characters inside string literals.
// 4. Keeps empty blocks (e.g., {}) on the same line.
// 5. Inserts newlines after `block_start` and before `block_end` (except for empty blocks).
// 6. Maintains existing line breaks from the input.
// 7. Treats an apostrophe inside a word (e.g. `don't`) as text, not as the start of a string
//    literal. A quote after a literal prefix (e.g. `r'{a}'`) still starts one.
//
// Example:
// ```v
// import strings
// input := 'User{name:"John" settings:{theme:"dark"}}'
// mut b := strings.new_builder(64)
// b.indent(input, indent_count: 2)
// println(b.str()) // Formatted output: 'User{\n  name:"John" settings:{\n    theme:"dark"\n  }\n}'
// ```
@[direct_array_access]
pub fn (mut b Builder) indent(s string, param IndentParam) {
	if s.len == 0 {
		return
	}

	mut state := IndentState.normal
	mut indent_level := param.starting_level
	mut string_char := `\0`
	mut at_line_start := true
	mut escaped := false
	mut after_block_start := false
	// Iterate by rune, not by byte, so that multi-byte UTF-8 characters are
	// written back unchanged instead of being re-encoded byte by byte.
	runes := s.runes()
	for i, c in runes {
		if after_block_start {
			after_block_start = false
			// Check for empty block (e.g., {})
			// Empty blocks stay on the same line
			if c == param.block_end {
				b.write_rune(c)
				continue
			}
			// Non-empty block: increase indentation and add newline
			indent_level++
			b.write_rune(`\n`)
			at_line_start = true
		}
		match state {
			// Normal state: process characters outside of string literals
			.normal {
				match c {
					`"`, `'` { // Note: quote characters for editor display "
						// An apostrophe inside a word, as in `don't`, is not a string
						// delimiter; treating it as one would leave the scanner in a
						// string until the end of the input.
						if c == `'` && is_apostrophe_in_word(runes, i) {
							if at_line_start {
								b.write_repeated_rune(param.indent_char,
									indent_level * param.indent_count)
								at_line_start = false
							}
							b.write_rune(c)
						} else {
							state = .in_string
							string_char = c
							escaped = false
							// Add indentation if at the start of a line
							if at_line_start {
								b.write_repeated_rune(param.indent_char,
									indent_level * param.indent_count)
								at_line_start = false
							}
							// Write the opening quote
							b.write_rune(c)
						}
					}
					param.block_start {
						// Start of a new block
						// Add indentation if at the start of a line
						if at_line_start {
							b.write_repeated_rune(param.indent_char,
								indent_level * param.indent_count)
							at_line_start = false
						}

						// Write the block start character
						b.write_rune(c)
						// The next rune decides whether this is an empty block.
						after_block_start = true
					}
					param.block_end {
						// End of a block
						// Decrease indentation level (but not below 0)
						if indent_level > 0 {
							indent_level--
						}

						// If not at the start of a line, add a newline
						if !at_line_start {
							b.write_rune(`\n`)
						}

						// Add indentation for the block end
						b.write_repeated_rune(param.indent_char, indent_level * param.indent_count)
						at_line_start = false

						b.write_rune(c)
					}
					` `, `\t`, `\r`, `\n` {
						// Whitespace characters
						// Only write whitespace if not at the start of a line
						if !at_line_start {
							b.write_rune(c)
						}

						// Newline resets the line start flag
						if c == `\n` {
							at_line_start = true
						}
					}
					else {
						// Any other character
						// Add indentation if at the start of a line
						if at_line_start {
							b.write_repeated_rune(param.indent_char,
								indent_level * param.indent_count)
							at_line_start = false
						}
						b.write_rune(c)
					}
				}
			}
			.in_string {
				// Inside a string literal: preserve all characters as-is
				b.write_rune(c)

				// Check for string termination.
				// The character must match the opening quote and not be escaped.
				// A backslash toggles the escaped flag, so an escaped backslash
				// (`\\`) does not escape the quote that follows it.
				if escaped {
					escaped = false
				} else if c == `\\` {
					escaped = true
				} else if c == string_char {
					state = .normal
					string_char = `\0`
				}
			}
		}
	}
	if after_block_start {
		// The input ended right after an opening block delimiter.
		b.write_rune(`\n`)
	}
}
