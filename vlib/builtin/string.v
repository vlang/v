// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module builtin

import strconv
import strings

/*
Note: A V string should be/is immutable from the point of view of
    V user programs after it is first created. A V string is
    also slightly larger than the equivalent C string because
    the V string also has an integer length attached.

    This tradeoff is made, since V strings are created just *once*,
    but potentially used *many times* over their lifetime.

    The V string implementation uses a struct, that has a .str field,
    which usually points to a C style 0 terminated memory block.
    This additional 0 is *very useful for C interoperability*.
    Unsafe string views can omit it.

    The .len field counts the string bytes, excluding any terminating 0.

    The 0 ending of .str, and the .len field, mean that in practice:
      a) a V string s can be used very easily, wherever a
         C string is needed, just by passing s.str,
         without a need for further conversion/copying.

      b) s.len gives the full byte count in constant time, including
         any embedded zero bytes. For a terminated string containing
         an embedded zero, C's strlen stops at that byte.

    Ordinary V code *does not need* to be concerned with the additional 0.
    String constructors that allocate their own storage add that byte.

    Failing to do this will lead to programs that work most of the
    time, when used with pure V functions, but fail in strange ways,
    when used with modules using C functions (for example os and so on).
*/
pub struct string {
pub:
	str &u8 = 0 // points to the string bytes, usually followed by a zero byte.
	len int // the number of bytes in the string, excluding any trailing terminator.
mut:
	is_lit int
	// NB string.is_lit is an enumeration of the following:
	// .is_lit == 0 => a fresh string, should be freed by autofree
	// .is_lit == 1 => a literal string from .rodata, should NOT be freed
	// .is_lit == -98761234 => already freed string, protects against double frees.
	// ---------> ^^^^^^^^^ calling free on these is a bug.
	// Any other value means that the string has been corrupted.
}

// runes returns an array of all the utf runes in the string `s`
// which is useful if you want random access to them
@[direct_array_access]
pub fn (s string) runes() []rune {
	mut runes := []rune{cap: s.len}
	for i := 0; i < s.len; i++ {
		r, char_len := utf8_decode_rune(unsafe { &s.str[i] }, s.len - i)
		runes << r
		if char_len > 1 {
			i += char_len - 1
		}
	}
	return runes
}

// graphemes returns the string split into Unicode grapheme clusters.
pub fn (s string) graphemes() []string {
	return string_graphemes_impl(s)
}

// cstring_to_vstring creates a new V string copy of the C style string,
// pointed by `s`. This function is most likely what you want to use when
// working with C style pointers to 0 terminated strings (i.e. `char*`).
// It is recommended to use it, unless you *do* understand the implications of
// tos/tos2/tos3/tos4/tos5 in terms of memory management and interactions with
// -autofree and `@[manualfree]`.
// It will panic, if the pointer `s` is 0.
@[unsafe]
pub fn cstring_to_vstring(const_s &char) string {
	s := unsafe { tos2(byteptr(const_s)) }
	return s.clone()
}

// tos_clone creates a new V string copy of the C style string, pointed by `s`.
// See also cstring_to_vstring (it is the same as it, the only difference is,
// that tos_clone expects `&u8`, while cstring_to_vstring expects &char).
// It will panic, if the pointer `s` is 0.
@[unsafe]
pub fn tos_clone(const_s &u8) string {
	s := unsafe { tos2(&u8(const_s)) }
	return s.clone()
}

// tos wraps `len` readable bytes at `s` as a V string without copying.
// Keep the input storage live while using the result. It panics if `s` is nil.
// C APIs that expect a C string need a zero byte at `s[len]`.
// Use `clone()` to get a terminated copy of a raw byte range.
@[unsafe]
pub fn tos(s &u8, len int) string {
	if s == 0 {
		panic('tos(): nil string')
	}
	return string{
		str: unsafe { s }
		len: len
	}
}

// tos2 creates a V string, given a C style pointer to a 0 terminated block.
// Note: the memory block pointed by s is *reused, not copied*!
// It will calculate the length first, thus it is more costly than `tos`.
// It will panic, when the pointer `s` is 0.
// It is the same as `tos3`, but for &u8 pointers, avoiding callsite casts.
// See also `tos_clone`.
@[unsafe]
pub fn tos2(s &u8) string {
	if s == 0 {
		panic('tos2: nil string')
	}
	return string{
		str: unsafe { s }
		len: unsafe { vstrlen(s) }
	}
}

// tos3 creates a V string, given a C style pointer to a 0 terminated block.
// Note: the memory block pointed by s is *reused, not copied*!
// It will calculate the length first, so it is more costly than tos.
// It will panic, when the pointer `s` is 0.
// It is the same as `tos2`, but for &char pointers, avoiding callsite casts.
// See also `tos_clone`.
@[unsafe]
pub fn tos3(s &char) string {
	if s == 0 {
		panic('tos3: nil string')
	}
	return string{
		str: unsafe { &u8(s) }
		len: unsafe { vstrlen_char(s) }
	}
}

// tos4 creates a V string, given a C style pointer to a 0 terminated block.
// Note: the memory block pointed by s is *reused, not copied*!
// It will calculate the length first, so it is more costly than tos.
// It returns '', when given a 0 pointer `s`, it does NOT panic.
// It is the same as `tos5`, but for &u8 pointers, avoiding callsite casts.
// See also `tos_clone`.
@[unsafe]
pub fn tos4(s &u8) string {
	if s == 0 {
		return ''
	}
	return string{
		str: unsafe { s }
		len: unsafe { vstrlen(s) }
	}
}

// tos5 creates a V string, given a C style pointer to a 0 terminated block.
// Note: the memory block pointed by s is *reused, not copied*!
// It will calculate the length first, so it is more costly than tos.
// It returns '', when given a 0 pointer `s`, it does NOT panic.
// It is the same as `tos4`, but for &char pointers, avoiding callsite casts.
// See also `tos_clone`.
@[unsafe]
pub fn tos5(s &char) string {
	if s == 0 {
		return ''
	}
	return string{
		str: unsafe { &u8(s) }
		len: unsafe { vstrlen_char(s) }
	}
}

// vstring converts a C style string to a V string.
// Note: the memory block pointed by `bp` is *reused, not copied*!
// Note: instead of `&u8(arr.data).vstring()`, do use `tos_clone(&u8(arr.data))`.
// Strings returned from this function will be normal V strings beside that,
// (i.e. they would be freed by V's -autofree mechanism, when they are no longer used).
// See also `tos_clone`.
@[unsafe]
pub fn (bp &u8) vstring() string {
	return string{
		str: unsafe { bp }
		len: unsafe { vstrlen(bp) }
	}
}

// vstring_with_len converts a C style 0 terminated string to a V string.
// Note: the memory block pointed by `bp` is *reused, not copied*!
// This method has lower overhead compared to .vstring(), since it
// does not need to calculate the length of the 0 terminated string.
// See also `tos_clone`.
@[unsafe]
pub fn (bp &u8) vstring_with_len(len int) string {
	return string{
		str:    unsafe { bp }
		len:    len
		is_lit: 0
	}
}

// vstring converts a C style string to a V string.
// Note: the memory block pointed by `bp` is *reused, not copied*!
// Strings returned from this function will be normal V strings beside that,
// (i.e. they would be freed by V's -autofree mechanism, when they are
// no longer used).
// Note: instead of `&u8(a.data).vstring()`, use `tos_clone(&u8(a.data))`.
// See also `tos_clone`.
@[unsafe]
pub fn (cp &char) vstring() string {
	return string{
		str:    &u8(cp)
		len:    unsafe { vstrlen_char(cp) }
		is_lit: 0
	}
}

// vstring_with_len converts a C style 0 terminated string to a V string.
// Note: the memory block pointed by `bp` is *reused, not copied*!
// This method has lower overhead compared to .vstring(), since it
// does not calculate the length of the 0 terminated string.
// See also `tos_clone`.
@[unsafe]
pub fn (cp &char) vstring_with_len(len int) string {
	return string{
		str:    &u8(cp)
		len:    len
		is_lit: 0
	}
}

// vstring_literal converts a C style string to a V string.
// Note: the memory block pointed by `bp` is *reused, not copied*!
// NB2: unlike vstring, vstring_literal will mark the string
// as a literal, so it will not be freed by -autofree.
// This is suitable for readonly strings, C string literals etc,
// that can be read by the V program, but that should not be
// managed/freed by it, for example `os.args` is implemented using it.
// See also `tos_clone`.
@[unsafe]
pub fn (bp &u8) vstring_literal() string {
	return string{
		str:    unsafe { bp }
		len:    unsafe { vstrlen(bp) }
		is_lit: 1
	}
}

// vstring_with_len converts a C style string to a V string.
// Note: the memory block pointed by `bp` is *reused, not copied*!
// This method has lower overhead compared to .vstring_literal(), since it
// does not need to calculate the length of the 0 terminated string.
// See also `tos_clone`.
@[unsafe]
pub fn (bp &u8) vstring_literal_with_len(len int) string {
	return string{
		str:    unsafe { bp }
		len:    len
		is_lit: 1
	}
}

// vstring_literal converts a C style string char* pointer to a V string.
// Note: the memory block pointed by `bp` is *reused, not copied*!
// See also `byteptr.vstring_literal` for more details.
// See also `tos_clone`.
@[unsafe]
pub fn (cp &char) vstring_literal() string {
	return string{
		str:    &u8(cp)
		len:    unsafe { vstrlen_char(cp) }
		is_lit: 1
	}
}

// vstring_literal_with_len converts a C style string char* pointer,
// to a V string.
// Note: the memory block pointed by `bp` is *reused, not copied*!
// This method has lower overhead compared to .vstring_literal(), since it
// does not need to calculate the length of the 0 terminated string.
// See also `tos_clone`.
@[unsafe]
pub fn (cp &char) vstring_literal_with_len(len int) string {
	return string{
		str:    &u8(cp)
		len:    len
		is_lit: 1
	}
}

// len_utf8 returns the number of runes contained in the string `s`.
pub fn (s string) len_utf8() int {
	mut l := 0
	mut i := 0
	for i < s.len {
		l++
		i += int(((u32(0xe5000000) >> ((unsafe { s.str[i] } >> 3) & 0x1e)) & 3) + 1)
	}
	return l
}

// is_pure_ascii returns whether the string contains only ASCII characters.
// Note that UTF8 encodes such characters in just 1 byte:
// 1 byte:  0xxxxxxx
// 2 bytes: 110xxxxx 10xxxxxx
// 3 bytes: 1110xxxx 10xxxxxx 10xxxxxx
// 4 bytes: 11110xxx 10xxxxxx 10xxxxxx 10xxxxxx
@[direct_array_access]
pub fn (s string) is_pure_ascii() bool {
	$if @BACKEND == 'c' {
		// The word loop needs an optimizing C compiler to pay off; tcc's
		// per-byte code is slow enough that it wins there too.
		$if prod || tinyc {
			hi := u64(0x8080808080808080)
			mut i := 0
			// A word with no high bits holds eight ASCII bytes.
			for ; i + 8 <= s.len; i += 8 {
				mut w := u64(0)
				// vmemcpy permits the unaligned read; it becomes a plain word load.
				unsafe { vmemcpy(&w, s.str + i, 8) }
				if w & hi != 0 {
					return false
				}
			}
			for ; i < s.len; i++ {
				if s[i] >= 0x80 {
					return false
				}
			}
			return true
		}
	}
	for i in 0 .. s.len {
		if s[i] >= 0x80 {
			return false
		}
	}
	return true
}

// clone_static returns `a` itself when it is a literal, which is never freed, and an independent
// copy of any other string. It should be used only in -autofree generated code.
@[inline]
fn (a string) clone_static() string {
	if a.is_lit != 1 {
		return a.clone()
	}
	// Autofree clones a parameter that a function returns, so build the header anew.
	return string{
		str:    a.str
		len:    a.len
		is_lit: 1
	}
}

// option_clone_static returns an independent copy of a given array when lhs is an option type.
// It should be used only in -autofree generated code.
@[inline]
fn (a string) option_clone_static() ?string {
	return ?string(a.clone())
}

// clone returns a copy of the V string `a`.
@[inline]
pub fn (a string) clone() string {
	if a.len <= 0 {
		return ''
	}
	mut b := string{
		str: unsafe { malloc_string_buffer(a.len + 1) }
		len: a.len
	}
	unsafe {
		vmemcpy_unchecked(b.str, a.str, a.len)
		b.str[a.len] = 0
	}
	return b
}

// replace_once replaces the first occurrence of `rep` with the string passed in `with`.
// An empty `rep` inserts `with` at the start of `s`.
pub fn (s string) replace_once(rep string, with string) string {
	if rep.len == 0 {
		return with + s
	}
	idx := s.index_(rep)
	if idx == -1 {
		return s.clone()
	}
	// return s.substr(0, idx) + with + s.substr(idx + rep.len, s.len)
	//
	// Avoid an extra allocation here by using substr_unsafe
	// string_plus copies from both strings via vmemcpy, so it's safe.
	//
	// return s.substr_unsafe(0, idx) + with + s.substr_unsafe(idx + rep.len, s.len)
	return s.substr_unsafe(0, idx).plus_two(with, s.substr_unsafe(idx + rep.len, s.len))
}

const replace_stack_buffer_size = 10

// replace replaces all occurrences of `rep` with the string passed in `with`.
@[direct_array_access; manualfree]
pub fn (s string) replace(rep string, with string) string {
	if s.len == 0 || rep.len == 0 || rep.len > s.len {
		return s.clone()
	}
	if !s.contains(rep) {
		return s.clone()
	}
	mut pidxs_len := 0
	pidxs_cap := s.len / rep.len
	mut stack_idxs := [replace_stack_buffer_size]int{}
	mut pidxs := unsafe { &stack_idxs[0] }
	if pidxs_cap > replace_stack_buffer_size {
		pidxs = unsafe { &int(malloc(int(sizeof(int)) * pidxs_cap)) }
	}
	defer {
		if pidxs_cap > replace_stack_buffer_size {
			unsafe { free(pidxs) }
		}
	}
	mut idx := 0
	for {
		idx = s.index_after_(rep, idx)
		if idx == -1 {
			break
		}
		unsafe {
			pidxs[pidxs_len] = idx
			pidxs_len++
		}
		idx += rep.len
	}
	// Dont change the string if there's nothing to replace
	if pidxs_len == 0 {
		return s.clone()
	}
	// Now we know the number of replacements we need to do and we can calc the len of the new string
	new_len := s.len + pidxs_len * (with.len - rep.len)
	mut b := unsafe { malloc_string_buffer(new_len + 1) } // add space for the null byte at the end
	// Fill the new string
	mut b_i := 0
	mut s_idx := 0
	for j in 0 .. pidxs_len {
		rep_pos := unsafe { pidxs[j] }
		// copy everything up to piece being replaced
		before_len := rep_pos - s_idx
		unsafe { vmemcpy(&b[b_i], &s.str[s_idx], before_len) }
		b_i += before_len
		s_idx = rep_pos + rep.len // move string index past replacement
		// copy replacement piece
		unsafe { vmemcpy(&b[b_i], &with.str[0], with.len) }
		b_i += with.len
	}
	if s_idx < s.len {
		// if any original after last replacement, copy it
		unsafe { vmemcpy(&b[b_i], &s.str[s_idx], s.len - s_idx) }
	}
	unsafe {
		b[new_len] = 0
		return tos(b, new_len)
	}
}

struct RepIndex {
	idx     int
	val_idx int
}

// replace_each replaces all occurrences of the string pairs given in `vals`.
// Pairs with an empty search string are ignored; empty replacement strings remove matches.
// Earlier pairs take precedence over overlapping matches. Replacements are not searched again.
// Search and replacement strings may contain NUL bytes.
// Example: assert 'ABCD'.replace_each(['B','C/','C','D','D','C']) == 'AC/DC'
@[direct_array_access]
pub fn (s string) replace_each(vals []string) string {
	if s.len == 0 || vals.len == 0 {
		return s.clone()
	}
	if vals.len % 2 != 0 {
		eprintln('string.replace_each(): odd number of strings')
		return s.clone()
	}
	mut fixed_width := true
	for i := 0; i < vals.len; i += 2 {
		if vals[i].len > 1 {
			return s.replace_each_general(vals)
		}
		if vals[i + 1].len != 1 {
			fixed_width = false
		}
	}
	if fixed_width {
		return s.translate_bytes(vals)
	}
	return s.replace_each_byte(vals)
}

// For byte-to-byte translations the output size is known. Fill the table
// backwards so the first rule for each byte takes precedence.
@[direct_array_access]
fn (s string) translate_bytes(vals []string) string {
	mut table := [256]u8{}
	for i in 0 .. 256 {
		table[i] = u8(i)
	}
	for i := vals.len - 2; i >= 0; i -= 2 {
		if vals[i].len != 0 {
			table[vals[i][0]] = vals[i + 1][0]
		}
	}
	if s.len == max_int {
		panic('string.replace_each(): result is too large')
	}
	// Each input byte writes one output byte, followed by a terminator.
	mut buf := unsafe { malloc_string_buffer(s.len + 1) }
	for i, c in s {
		unsafe { buf[i] = table[c] }
	}
	unsafe {
		buf[s.len] = 0
		return tos(buf, s.len)
	}
}

// Single-byte matches cannot overlap unless their keys are identical. Count the
// input once, then apply length changes in pair order just like replace_each.
@[direct_array_access]
fn (s string) replace_each_byte(vals []string) string {
	mut counts := [256]int{}
	if vals.len == 2 {
		// A single key needs only a scalar count, which can be vectorized.
		if vals[0].len == 0 {
			return s.clone()
		}
		counts[vals[0][0]] = s.count(vals[0])
	} else {
		for c in s {
			counts[c]++
		}
	}
	// Replacement indices are odd, so zero means "copy the original byte".
	mut replacements := [256]int{}
	mut new_len := s.len
	mut matches := 0
	mut last_rule := 0
	for i := 0; i < vals.len; i += 2 {
		if vals[i].len == 0 {
			continue
		}
		c := vals[i][0]
		if counts[c] == 0 || replacements[c] != 0 {
			continue
		}
		matches += counts[c]
		last_rule = i
		replacements[c] = i + 1
		delta := vals[i + 1].len - 1
		if delta > 0 && counts[c] > (max_int - 1 - new_len) / delta {
			panic('string.replace_each(): result is too large')
		}
		new_len += counts[c] * delta
	}
	if matches == 0 {
		return s.clone()
	}
	if new_len == max_int {
		panic('string.replace_each(): result is too large')
	}
	// For one sparse key, skip long unchanged spans with the byte search.
	// Dense matches are cheaper to handle inline than with two copies per hit.
	key := vals[last_rule][0]
	if matches == counts[key] && matches <= s.len / 32 {
		return s.replace_sparse_byte(key, vals[last_rule + 1], new_len)
	}
	// Each byte contributes exactly the length accounted for above, plus a
	// single trailing NUL for the whole string.
	mut buf := unsafe { malloc_string_buffer(new_len + 1) }
	mut pos := 0
	for c in s {
		idx := replacements[c]
		if idx == 0 {
			unsafe { buf[pos] = c }
			pos++
		} else {
			with := vals[idx]
			unsafe { vmemcpy(buf + pos, with.str, with.len) }
			pos += with.len
		}
	}
	unsafe {
		buf[new_len] = 0
		return tos(buf, new_len)
	}
}

fn (s string) replace_sparse_byte(key u8, with string, new_len int) string {
	// The caller counted every occurrence and checked the exact output size.
	mut buf := unsafe { malloc_string_buffer(new_len + 1) }
	mut start := 0
	mut pos := 0
	for start < s.len {
		offset := string_index_byte(unsafe { s.str + start }, s.len - start, key)
		if offset < 0 {
			unsafe { vmemcpy(buf + pos, s.str + start, s.len - start) }
			break
		}
		unsafe {
			vmemcpy(buf + pos, s.str + start, offset)
			vmemcpy(buf + pos + offset, with.str, with.len)
		}
		pos += offset + with.len
		start += offset + 1
	}
	unsafe {
		buf[new_len] = 0
		return tos(buf, new_len)
	}
}

@[direct_array_access]
fn (s string) replace_each_general(vals []string) string {
	mut new_len := s.len
	mut idxs := []RepIndex{cap: 6}
	mut consumed := []bool{len: s.len}
	defer {
		unsafe {
			idxs.free()
			consumed.free()
		}
	}
	for rep_i := 0; rep_i < vals.len; rep_i += 2 {
		rep := vals[rep_i]
		with := vals[rep_i + 1]
		if rep.len == 0 {
			continue
		}
		mut idx := 0
		for idx < s.len {
			for idx < s.len && consumed[idx] {
				idx++
			}
			mut end := idx
			for end < s.len && !consumed[end] {
				end++
			}
			// Search only unconsumed spans, so overlapping matches cannot restart the search.
			span := s.substr_borrowed(idx, end)
			span_start := idx
			mut offset := 0
			for {
				offset = span.index_after_(rep, offset)
				if offset == -1 {
					break
				}
				idx = span_start + offset
				// Track matches separately so every byte, including NUL, remains searchable.
				for i in idx .. idx + rep.len {
					consumed[i] = true
				}
				if with.len > rep.len && new_len > max_int - 1 - (with.len - rep.len) {
					panic('string.replace_each(): result is too large')
				}
				new_len += with.len - rep.len
				idxs << RepIndex{
					idx:     idx
					val_idx: rep_i
				}
				offset += rep.len
			}
			idx = end
		}
	}
	if idxs.len == 0 {
		return s.clone()
	}
	idxs.sort(a.idx < b.idx)
	if new_len == max_int {
		panic('string.replace_each(): result is too large')
	}
	mut buf := unsafe { malloc_string_buffer(new_len + 1) }
	mut buf_i := 0
	mut s_idx := 0
	for match_idx in idxs {
		before_len := match_idx.idx - s_idx
		if before_len > new_len - buf_i {
			panic('string.replace_each(): invalid result length')
		}
		unsafe { vmemcpy(buf + buf_i, s.str + s_idx, before_len) }
		buf_i += before_len
		with := vals[match_idx.val_idx + 1]
		if with.len > new_len - buf_i {
			panic('string.replace_each(): invalid result length')
		}
		unsafe { vmemcpy(buf + buf_i, with.str, with.len) }
		buf_i += with.len
		s_idx = match_idx.idx + vals[match_idx.val_idx].len
	}
	tail_len := s.len - s_idx
	if tail_len != new_len - buf_i {
		panic('string.replace_each(): invalid result length')
	}
	unsafe {
		vmemcpy(buf + buf_i, s.str + s_idx, tail_len)
		buf[new_len] = 0
		return tos(buf, new_len)
	}
}

// format replaces positional placeholders like `{0}` and `{1}` in `s`
// with the corresponding values from `args`.
// Use `{{` and `}}` to output literal braces.
@[direct_array_access]
pub fn (s string) format(args ...string) string {
	if s.len == 0 {
		return ''
	}
	mut out := strings.new_builder(s.len)
	mut i := 0
	for i < s.len {
		ch := s[i]
		if ch == `{` {
			if i + 1 < s.len && s[i + 1] == `{` {
				out.write_byte(`{`)
				i += 2
				continue
			}
			mut j := i + 1
			if j >= s.len || !s[j].is_digit() {
				out.write_byte(ch)
				i++
				continue
			}
			mut idx := 0
			mut overflowed := false
			for j < s.len && s[j].is_digit() {
				digit := int(s[j] - `0`)
				if idx > (max_int - digit) / 10 {
					overflowed = true
					break
				}
				idx = idx * 10 + digit
				j++
			}
			if !overflowed && j < s.len && s[j] == `}` {
				if idx < args.len {
					out.write_string(args[idx])
				} else {
					out.write_string(s[i..j + 1])
				}
				i = j + 1
				continue
			}
			out.write_byte(ch)
			i++
			continue
		}
		if ch == `}` && i + 1 < s.len && s[i + 1] == `}` {
			out.write_byte(`}`)
			i += 2
			continue
		}
		out.write_byte(ch)
		i++
	}
	return out.str()
}

// replace_char replaces all occurrences of the character `rep`, with `repeat` x the character passed in `with`.
// Example: assert '\tHello!'.replace_char(`\t`,` `,8) == '        Hello!'
@[direct_array_access]
pub fn (s string) replace_char(rep u8, with u8, repeat int) string {
	$if !no_bounds_checking {
		if repeat <= 0 {
			panic('string.replace_char(): tab length too short')
		}
	}
	if s.len == 0 {
		return s.clone()
	}
	// TODO: Allocating ints is expensive. Should be a stack array
	// - string.replace()
	mut idxs := []int{cap: s.len >> 2}
	defer { unsafe { idxs.free() } }
	// No need to do a contains(), it already traverses the entire string
	for i, ch in s {
		if ch == rep { // Found char? Mark its location
			idxs << i
		}
	}
	if idxs.len == 0 {
		return s.clone()
	}
	// Now we know the number of replacements we need to do and we can calc the len of the new string
	if repeat > 1 && idxs.len > (max_int - 1 - s.len) / (repeat - 1) {
		panic('string.replace_char(): result is too large')
	}
	new_len := s.len + idxs.len * (repeat - 1)
	mut b := unsafe { malloc_string_buffer(new_len + 1) } // add space for the null byte at the end
	if b == nil {
		panic('string.replace_char(): out of memory')
	}
	// Fill the new string
	mut b_i := 0
	mut s_idx := 0
	for rep_pos in idxs {
		for i in s_idx .. rep_pos { // copy everything up to piece being replaced
			unsafe {
				b[b_i] = s[i]
			}
			b_i++
		}
		s_idx = rep_pos + 1 // move string index past replacement
		for _ in 0 .. repeat { // copy replacement piece
			unsafe {
				b[b_i] = with
			}
			b_i++
		}
	}
	if s_idx < s.len { // if any original after last replacement, copy it
		for i in s_idx .. s.len {
			unsafe {
				b[b_i] = s[i]
			}
			b_i++
		}
	}
	unsafe {
		b[new_len] = 0
		return tos(b, new_len)
	}
}

// normalize_tabs replaces all tab characters with `tab_len` amount of spaces.
// Example: assert '\t\tpop rax\t; pop rax'.normalize_tabs(2) == '    pop rax  ; pop rax'
@[inline]
pub fn (s string) normalize_tabs(tab_len int) string {
	return s.replace_char(`\t`, ` `, tab_len)
}

// expand_tabs replaces tab characters (\t) in the input string with spaces to achieve proper column alignment .
// Example: assert 'AB\tHello!'.expand_tabs(4) == 'AB  Hello!'
pub fn (s string) expand_tabs(tab_len int) string {
	if tab_len <= 0 {
		return s.clone() // Handle invalid tab length
	}
	mut output := strings.new_builder(s.len)
	mut column := 0
	for r in s.runes_iterator() {
		match r {
			`\t` {
				spaces := tab_len - (column % tab_len)
				output.write_string(' '.repeat(spaces))
				column += spaces
			}
			`\n`, `\r` {
				output.write_rune(r)
				column = 0 // Reset on any line break
			}
			else {
				output.write_rune(r)
				column++ // Valid for most chars; consider Unicode wide chars
			}
		}
	}
	return output.str()
}

// bool returns `true` if the string equals the word "true" it will return `false` otherwise.
@[inline]
pub fn (s string) bool() bool {
	return s == 'true' || s == 't' // TODO: t for pg, remove
}

// string_int_base preserves decimal leading zeros in numeric conveniences,
// while explicit integer prefixes still select binary, octal, or hexadecimal.
@[inline]
fn string_int_base(s string) int {
	start := if s.len > 0 && s[0] in [`+`, `-`] { 1 } else { 0 }
	if s.len - start >= 2 && s[start] == `0`
		&& s[start + 1] in [`b`, `B`, `o`, `O`, `x`, `X`] {
		return 0
	}
	return 10
}

// i8 returns the value of the string as i8 `'1'.i8() == i8(1)`.
// Bare leading zeros remain decimal; use an explicit 0b, 0o, or 0x prefix for other bases.
@[inline]
pub fn (s string) i8() i8 {
	return i8(strconv.common_parse_int(s, string_int_base(s), 8, false, false) or { 0 })
}

// i16 returns the value of the string as i16 `'1'.i16() == i16(1)`.
// Bare leading zeros remain decimal; use an explicit 0b, 0o, or 0x prefix for other bases.
@[inline]
pub fn (s string) i16() i16 {
	return i16(strconv.common_parse_int(s, string_int_base(s), 16, false, false) or { 0 })
}

// i32 returns the value of the string as i32 `'1'.i32() == i32(1)`.
// Bare leading zeros remain decimal; use an explicit 0b, 0o, or 0x prefix for other bases.
@[inline]
pub fn (s string) i32() i32 {
	return i32(strconv.common_parse_int(s, string_int_base(s), 32, false, false) or { 0 })
}

// int returns the value of the string as an integer `'1'.int() == 1`.
// Bare leading zeros remain decimal; use an explicit 0b, 0o, or 0x prefix for other bases.
@[inline]
pub fn (s string) int() int {
	return int(strconv.common_parse_int(s, string_int_base(s), 0, false, false) or { 0 })
}

// i64 returns the value of the string as i64 `'1'.i64() == i64(1)`.
// Bare leading zeros remain decimal; use an explicit 0b, 0o, or 0x prefix for other bases.
@[inline]
pub fn (s string) i64() i64 {
	return strconv.common_parse_int(s, string_int_base(s), 64, false, false) or { 0 }
}

// f32 returns the value of the string as f32 `'1.0'.f32() == f32(1)`.
@[inline]
pub fn (s string) f32() f32 {
	return f32(strconv.atof64(s, allow_extra_chars: true, allow_overflow: true) or { 0 })
}

// f64 returns the value of the string as f64 `'1.0'.f64() == f64(1)`.
@[inline]
pub fn (s string) f64() f64 {
	return strconv.atof64(s, allow_extra_chars: true, allow_overflow: true) or { 0 }
}

// u8_array returns the value of the hex/bin string as u8 array.
// hex string example: `'0x11223344ee'.u8_array() == [u8(0x11),0x22,0x33,0x44,0xee]`.
// bin string example: `'0b1101_1101'.u8_array() == [u8(0xdd)]`.
// underscore in the string will be stripped.
pub fn (s string) u8_array() []u8 {
	// strip underscore in the string
	mut tmps := s.replace('_', '')
	if tmps.len == 0 {
		return []u8{}
	}
	tmps = tmps.to_lower_ascii()
	if tmps.starts_with('0x') {
		tmps = tmps[2..]
		if tmps.len == 0 {
			return []u8{}
		}
		// make sure every digit is valid hex digit
		if !tmps.contains_only('0123456789abcdef') {
			return []u8{}
		}
		// make sure tmps has even hex digits
		if tmps.len % 2 == 1 {
			tmps = '0' + tmps
		}

		mut ret := []u8{len: tmps.len / 2}
		for i in 0 .. ret.len {
			ret[i] = u8(tmps[2 * i..2 * i + 2].parse_uint(16, 8) or { 0 })
		}
		return ret
	} else if tmps.starts_with('0b') {
		tmps = tmps[2..]
		if tmps.len == 0 {
			return []u8{}
		}
		// make sure every digit is valid binary digit
		if !tmps.contains_only('01') {
			return []u8{}
		}
		// make sure tmps has multiple of 8 binary digits
		if tmps.len % 8 != 0 {
			tmps = '0'.repeat(8 - tmps.len % 8) + tmps
		}

		mut ret := []u8{len: tmps.len / 8}
		for i in 0 .. ret.len {
			ret[i] = u8(tmps[8 * i..8 * i + 8].parse_uint(2, 8) or { 0 })
		}
		return ret
	}
	return []u8{}
}

// u8 returns the value of the string as u8 `'1'.u8() == u8(1)`.
// Bare leading zeros remain decimal; use an explicit 0b, 0o, or 0x prefix for other bases.
@[inline]
pub fn (s string) u8() u8 {
	return u8(strconv.common_parse_uint(s, string_int_base(s), 8, false, false) or { 0 })
}

// u16 returns the value of the string as u16 `'1'.u16() == u16(1)`.
// Bare leading zeros remain decimal; use an explicit 0b, 0o, or 0x prefix for other bases.
@[inline]
pub fn (s string) u16() u16 {
	return u16(strconv.common_parse_uint(s, string_int_base(s), 16, false, false) or { 0 })
}

// u32 returns the value of the string as u32 `'1'.u32() == u32(1)`.
// Bare leading zeros remain decimal; use an explicit 0b, 0o, or 0x prefix for other bases.
@[inline]
pub fn (s string) u32() u32 {
	return u32(strconv.common_parse_uint(s, string_int_base(s), 32, false, false) or { 0 })
}

// u64 returns the value of the string as u64 `'1'.u64() == u64(1)`.
// Bare leading zeros remain decimal; use an explicit 0b, 0o, or 0x prefix for other bases.
@[inline]
pub fn (s string) u64() u64 {
	return strconv.common_parse_uint(s, string_int_base(s), 64, false, false) or { 0 }
}

// parse_uint is like `parse_int` but for unsigned numbers
//
// This method directly exposes the `parse_uint` function from `strconv`
// as a method on `string`. For more advanced features,
// consider calling `strconv.common_parse_uint` directly.
@[inline]
pub fn (s string) parse_uint(_base int, _bit_size int) !u64 {
	return strconv.parse_uint(s, _base, _bit_size)
}

// parse_int interprets a string s in the given base (0, 2 to 36) and
// bit size (0 to 64) and returns the corresponding value i.
//
// If the base argument is 0, the true base is implied by the string's
// prefix: 2 for "0b", 8 for "0" or "0o", 16 for "0x", and 10 otherwise.
// Also, for argument base 0 only, underscore characters are permitted
// as defined by the Go syntax for integer literals.
//
// The bitSize argument specifies the integer type
// that the result must fit into. Bit sizes 0, 8, 16, 32, and 64
// correspond to int, int8, int16, int32, and int64.
// If bitSize is below 0 or above 64, an error is returned.
//
// This method directly exposes the `parse_int` function from `strconv`
// as a method on `string`. For more advanced features,
// consider calling `strconv.common_parse_int` directly.
@[inline]
pub fn (s string) parse_int(_base int, _bit_size int) !i64 {
	return strconv.parse_int(s, _base, _bit_size)
}

@[direct_array_access; inline]
fn (s string) == (a string) bool {
	if s.str == 0 {
		// Nil string: equal only to another nil/empty string.
		// This can happen with zero-initialized struct fields in the native backend.
		return a.str == 0 || a.len == 0
	}
	if s.len != a.len {
		return false
	}
	if s.str == a.str {
		return true
	}
	$if prod && !tinyc && !msvc && !native {
		return string_content_equal(s.str, a.str, a.len)
	}
	return unsafe { vmemcmp(s.str, a.str, a.len) == 0 }
}

// compare returns -1 if `s` < `a`, 0 if `s` == `a`, and 1 if `s` > `a`
@[direct_array_access]
pub fn (s string) compare(a string) int {
	min_len := if s.len < a.len { s.len } else { a.len }
	if min_len > 0 {
		// memcmp orders bytes as unsigned, exactly like comparing the u8 elements.
		cmp := unsafe { vmemcmp(s.str, a.str, min_len) }
		if cmp != 0 {
			return if cmp < 0 { -1 } else { 1 }
		}
	}
	if s.len < a.len {
		return -1
	}
	if s.len > a.len {
		return 1
	}
	return 0
}

@[direct_array_access]
fn (s string) < (a string) bool {
	min_len := if s.len < a.len { s.len } else { a.len }
	if min_len > 0 {
		// memcmp orders bytes as unsigned, exactly like comparing the u8 elements;
		// sorted symbol names share long prefixes that a byte loop walks slowly.
		cmp := unsafe { vmemcmp(s.str, a.str, min_len) }
		if cmp != 0 {
			return cmp < 0
		}
	}
	return s.len < a.len
}

@[direct_array_access; inline]
fn (s string) + (a string) string {
	return string_concat_pair(s, a)
}

@[direct_array_access; inline]
fn string_concat_pair(s string, a string) string {
	slen := if s.len > 0 { s.len } else { 0 }
	alen := if a.len > 0 { a.len } else { 0 }
	if alen > max_int - 1 - slen {
		panic('string concat: result is too large')
	}
	new_len := alen + slen
	mut res := string{
		str: unsafe { malloc_string_buffer(new_len + 1) }
		len: new_len
	}
	unsafe {
		if slen > 0 {
			vmemcpy_unchecked(res.str, s.str, slen)
		}
		if alen > 0 {
			vmemcpy_unchecked(res.str + slen, a.str, alen)
		}
		res.str[new_len] = 0 // V strings are not null terminated, but just in case
	}
	return res
}

// string_plus_many concatenates several strings with a single allocation.
@[direct_array_access; inline; markused]
fn string_plus_many(data_len int, input_base &string) string {
	// Most interpolation and qualified-name joins have two or three parts.
	// Keep their lengths and copies straight-line, without two dynamic loops.
	if data_len == 3 {
		return unsafe { input_base[0].plus_two(input_base[1], input_base[2]) }
	}
	if data_len == 2 {
		return unsafe { string_concat_pair(input_base[0], input_base[1]) }
	}
	return string_plus_many_general(data_len, input_base)
}

@[direct_array_access]
fn string_plus_many_general(data_len int, input_base &string) string {
	mut total := u64(0)
	for i := 0; i < data_len; i++ {
		part := unsafe { input_base[i] }
		part_len := u64(if part.len > 0 { part.len } else { 0 })
		if part_len > u64(max_int - 1) - total {
			panic('string concat: result is too large')
		}
		total += part_len
	}
	new_len := int(total)
	mut res := string{
		str: unsafe { malloc_string_buffer(new_len + 1) }
		len: new_len
	}
	mut offset := 0
	for i := 0; i < data_len; i++ {
		// Like the length loop, read each part as an unsafe alias: -autofree copies a
		// part declared inside an unsafe block before it is copied into the result.
		part := unsafe { input_base[i] }
		part_len := if part.len > 0 { part.len } else { 0 }
		if part_len > 0 {
			unsafe { vmemcpy_unchecked(res.str + offset, part.str, part_len) }
			offset += part_len
		}
	}
	unsafe {
		res.str[new_len] = 0 // V strings are not null terminated, but just in case
	}
	return res
}

// for `s + s2 + s3`, an optimization (faster than string_plus(string_plus(s1, s2), s3))
@[direct_array_access; inline]
fn (s string) plus_two(a string, b string) string {
	slen := if s.len > 0 { s.len } else { 0 }
	alen := if a.len > 0 { a.len } else { 0 }
	blen := if b.len > 0 { b.len } else { 0 }
	mut total := slen
	if alen > max_int - 1 - total {
		panic('string concat: result is too large')
	}
	total += alen
	if blen > max_int - 1 - total {
		panic('string concat: result is too large')
	}
	total += blen
	new_len := total
	mut res := string{
		str: unsafe { malloc_string_buffer(new_len + 1) }
		len: new_len
	}
	unsafe {
		if slen > 0 {
			vmemcpy_unchecked(res.str, s.str, slen)
		}
		if alen > 0 {
			vmemcpy_unchecked(res.str + slen, a.str, alen)
		}
		if blen > 0 {
			vmemcpy_unchecked(res.str + slen + alen, b.str, blen)
		}
		res.str[new_len] = 0 // V strings are not null terminated, but just in case
	}
	return res
}

// split_any splits the string to an array by any of the UTF-8 runes in `delim`.
// If the delimiter string is empty then `.split()` is used.
// Example: assert "first row\nsecond row".split_any(" \n") == ['first', 'row', 'second', 'row']
@[direct_array_access]
pub fn (s string) split_any(delim string) []string {
	mut res := []string{}
	unsafe { res.flags.set(.noslices) }
	defer { unsafe { res.flags.clear(.noslices) } }
	mut i := 0
	// check empty source string
	if s.len > 0 {
		// if empty delimiter string using default split
		if delim.len <= 0 {
			return s.split('')
		}
		delim_runes := delim.runes()
		mut j := 0
		for j < s.len {
			r, char_len := utf8_decode_rune(unsafe { &s.str[j] }, s.len - j)
			mut is_delim := false
			for delim_rune in delim_runes {
				if r == delim_rune {
					is_delim = true
					break
				}
			}
			if is_delim {
				res << s[i..j]
				i = j + char_len
			}
			j += char_len
		}
		if i < s.len {
			res << s[i..]
		}
	}
	return res
}

// rsplit_any splits the string by UTF-8 runes in `delim`, in reverse order.
// If the delimiter string is empty then `.rsplit()` is used.
// Example: assert "first row\nsecond row".rsplit_any(" \n") == ['row', 'second', 'row', 'first']
@[direct_array_access]
pub fn (s string) rsplit_any(delim string) []string {
	mut res := []string{}
	unsafe { res.flags.set(.noslices) }
	defer { unsafe { res.flags.clear(.noslices) } }
	mut i := s.len - 1
	if s.len > 0 {
		if delim.len <= 0 {
			return s.rsplit('')
		}
		mut rbound := s.len
		delim_runes := delim.runes()
		for i >= 0 {
			// find the start of the rune ending at byte `i`
			mut start := i
			for start > 0 && i - start < 3 && utf8_is_continuation(s[start]) {
				start--
			}
			mut r, mut char_len := utf8_decode_rune(unsafe { &s.str[start] }, s.len - start)
			if start + char_len != i + 1 {
				// Decode exactly one in-bounds byte of the malformed suffix as a replacement.
				start = i
				r, char_len = utf8_decode_rune(unsafe { &s.str[start] }, 1)
			}
			mut is_delim := false
			for delim_rune in delim_runes {
				if r == delim_rune {
					is_delim = true
					break
				}
			}
			if is_delim {
				res << s[start + char_len..rbound]
				rbound = start
			}
			i = start - 1
		}
		if rbound > 0 {
			res << s[..rbound]
		}
	}
	return res
}

// split splits the string into an array of strings at the given delimiter.
// If `delim` is empty the string is split by it's characters.
// Example: assert 'DEF'.split('') == ['D','E','F']
// Example: assert 'A B C'.split(' ') == ['A','B','C']
@[inline]
pub fn (s string) split(delim string) []string {
	return s.split_nth(delim, 0)
}

// rsplit splits the string into an array of strings at the given delimiter, starting from the right.
// If `delim` is empty the string is split by it's characters.
// Example: assert 'DEF'.rsplit('') == ['F','E','D']
// Example: assert 'A B C'.rsplit(' ') == ['C','B','A']
@[inline]
pub fn (s string) rsplit(delim string) []string {
	return s.rsplit_nth(delim, 0)
}

// split_once splits the string into a pair of strings at the given delimiter.
// Example:
// ```v
// path, ext := 'file.ts.dts'.split_once('.')?
// assert path == 'file'
// assert ext == 'ts.dts'
pub fn (s string) split_once(delim string) ?(string, string) {
	result := s.split_nth(delim, 2)

	if result.len != 2 {
		return none
	}

	return result[0], result[1]
}

// rsplit_once splits the string into a pair of strings at the given delimiter, starting from the right.
// NOTE: rsplit_once returns the string at the left side of the delimiter as first part of the pair.
// Example:
// ```v
// path, ext := 'file.ts.dts'.rsplit_once('.')?
// assert path == 'file.ts'
// assert ext == 'dts'
// ```
pub fn (s string) rsplit_once(delim string) ?(string, string) {
	result := s.rsplit_nth(delim, 2)

	if result.len != 2 {
		return none
	}

	return result[1], result[0]
}

// split_n splits the string based on the passed `delim` substring.
// It returns the first Nth parts. When N=0, return all the splits.
// The last returned element has the remainder of the string, even if
// the remainder contains more `delim` substrings.
pub fn (s string) split_n(delim string, n int) []string {
	return s.split_nth(delim, n)
}

// split_nth splits the string based on the passed `delim` substring.
// It returns the first Nth parts. When N=0, return all the splits.
// The last returned element has the remainder of the string, even if
// the remainder contains more `delim` substrings.
// With an empty `delim` each part is one rune, not one byte, so a multi-byte
// character is never split across parts; see https://github.com/vlang/v/issues/29834 .
// Example: assert 'αβγ'.split('') == ['α', 'β', 'γ']
@[direct_array_access]
pub fn (s string) split_nth(delim string, nth int) []string {
	mut res := []string{}
	unsafe { res.flags.set(.noslices) } // allow freeing of old data during <<
	match delim.len {
		0 {
			// Walk runes, keeping the byte offset of each, so a part is always a
			// whole character and the `nth` remainder slots on a rune boundary.
			mut i := 0
			for i < s.len {
				_, mut char_len := utf8_decode_rune(unsafe { &s.str[i] }, s.len - i)
				if char_len < 1 {
					// Should not happen for valid UTF-8, but a zero or negative
					// step would loop for ever, so advance defensively.
					char_len = 1
				}
				if nth > 0 && res.len == nth - 1 {
					res << s[i..]
					break
				}
				res << s[i..i + char_len]
				i += char_len
			}
		}
		1 {
			delim_byte := delim[0]
			mut start := 0
			for i, ch in s {
				if ch == delim_byte {
					if nth > 0 && res.len == nth - 1 {
						break
					}
					res << s.substr(start, i)
					start = i + 1
				}
			}
			if nth < 1 || res.len < nth {
				res << s[start..]
			}
		}
		else {
			mut start := 0
			// Add up to `nth` segments left of every occurrence of the delimiter.
			for i := 0; i + delim.len <= s.len; {
				if unsafe { s.substr_unsafe(i, i + delim.len) } == delim {
					if nth > 0 && res.len == nth - 1 {
						break
					}
					res << s.substr(start, i)
					i += delim.len
					start = i
				} else {
					i++
				}
			}
			// Then add the remaining part of the string as the last segment.
			if nth < 1 || res.len < nth {
				res << s[start..]
			}
		}
	}
	// Copies of the result share its buffer. A defer would clear only the local flag.
	unsafe { res.flags.clear(.noslices) }
	return res
}

// split_next returns the next part of `s.split(delim)` for a nonempty `delim`, starting at
// `*pos`, and moves `*pos` past the delimiter that ends it, or past the end of `s` after the
// last part. The compiler lowers `for part in s.split('lit') {` to calls of it, which yields
// the same parts as `split` without building the array first.
@[direct_array_access]
fn (s string) split_next(delim string, pos &int) string {
	start := *pos
	mut end := -1
	if delim.len == 1 {
		i := string_index_byte(unsafe { s.str + start }, s.len - start, delim.str[0])
		if i >= 0 {
			end = start + i
		}
	} else {
		end = s.index_after_(delim, start)
	}
	if end < 0 {
		unsafe {
			*pos = s.len + 1
		}
		return s.substr(start, s.len)
	}
	unsafe {
		*pos = end + delim.len
	}
	return s.substr(start, end)
}

// rsplit_nth splits the string based on the passed `delim` substring in reverse order.
// It returns the first Nth parts. When N=0, return all the splits.
// The last returned element has the remainder of the string, even if
// the remainder contains more `delim` substrings.
// When splitting at a nonempty delimiter, an end match produces an empty first part.
// An empty delimiter splits complete UTF-8 runes in reverse order.
@[direct_array_access]
pub fn (s string) rsplit_nth(delim string, nth int) []string {
	mut res := []string{}
	unsafe { res.flags.set(.noslices) } // allow freeing of old data during <<
	defer { unsafe { res.flags.clear(.noslices) } }
	match delim.len {
		0 {
			// Collect the rune boundaries forward, then walk them back, so the
			// `nth` remainder is the leading runes rather than a byte prefix.
			mut starts := []int{cap: 8}
			mut ends := []int{cap: 8}
			mut i := 0
			for i < s.len {
				_, mut char_len := utf8_decode_rune(unsafe { &s.str[i] }, s.len - i)
				if char_len < 1 {
					char_len = 1
				}
				starts << i
				ends << i + char_len
				i += char_len
			}
			for j := ends.len - 1; j >= 0; j-- {
				if nth > 0 && res.len == nth - 1 {
					res << s[..ends[j]]
					break
				}
				res << s[starts[j]..ends[j]]
			}
		}
		1 {
			delim_byte := delim[0]
			mut rbound := s.len
			for i := s.len - 1; i >= 0; i-- {
				if s[i] == delim_byte {
					if nth > 0 && res.len == nth - 1 {
						break
					}
					res << s[i + 1..rbound]
					rbound = i
				}
			}
			if nth < 1 || res.len < nth {
				res << s[..rbound]
			}
		}
		else {
			mut rbound := s.len
			for i := s.len - delim.len; i >= 0; i-- {
				if unsafe { s.substr_unsafe(i, i + delim.len) } == delim {
					if nth > 0 && res.len == nth - 1 {
						break
					}
					res << s[i + delim.len..rbound]
					rbound = i
					// Step past the delimiter; the loop's own `i--`
					// then lands on the next non-overlapping start.
					i -= delim.len - 1
				}
			}
			if nth < 1 || res.len < nth {
				res << s[..rbound]
			}
		}
	}

	return res
}

// split_into_lines splits the string by newline characters.
// newlines are stripped.
// `\r` (MacOS), `\n` (POSIX), and `\r\n` (WinOS) line endings are all supported (including mixed line endings).
// NOTE: algorithm is "greedy", consuming '\r\n' as a single line ending with higher priority than '\r' and '\n' as multiple endings
@[direct_array_access]
pub fn (s string) split_into_lines() []string {
	mut res := []string{}
	if s.len == 0 {
		return res
	}
	unsafe { res.flags.set(.noslices) } // allow freeing of old data during <<
	defer { unsafe { res.flags.clear(.noslices) } }
	cr := `\r`
	lf := `\n`
	mut line_start := 0
	for i := 0; i < s.len; i++ {
		if line_start <= i {
			if s[i] == lf {
				res << if line_start == i { '' } else { s[line_start..i] }
				line_start = i + 1
			} else if s[i] == cr {
				res << if line_start == i { '' } else { s[line_start..i] }
				if (i + 1) < s.len && s[i + 1] == lf {
					line_start = i + 2
				} else {
					line_start = i + 1
				}
			}
		}
	}
	if line_start < s.len {
		res << s[line_start..]
	}
	return res
}

// split_by_space splits the string by whitespace (any of ` `, `\n`, `\t`, `\v`, `\f`, `\r`).
// Repeated, trailing or leading whitespaces will be omitted.
pub fn (s string) split_by_space() []string {
	mut res := []string{}
	unsafe { res.flags.set(.noslices) }
	defer { unsafe { res.flags.clear(.noslices) } }
	for word in s.split_any(' \n\t\v\f\r') {
		if word != '' {
			res << word
		}
	}
	return res
}

// substr returns the string between index positions `start` and `end`.
// Example: assert 'ABCD'.substr(1,3) == 'BC'
@[direct_array_access; inline]
pub fn (s string) substr(start int, _end int) string {
	// WARNNING: The is a temp solution for bootstrap!
	end := if _end == max_i64 || _end == max_i32 { s.len } else { _end } // max_int
	$if !no_bounds_checking {
		if start > end || start > s.len || end > s.len || start < 0 || end < 0 {
			s.substr_panic(start, end)
		}
	}
	$if checked_unsafe ? {
		// The length may be torn: anchor the copied range in the allocation.
		if end > start {
			cu_checked_index(s.str, i64(start), 1)
			cu_checked_index(s.str, i64(end - 1), 1)
		}
	}
	len := end - start
	if len == s.len {
		return s.clone()
	}
	mut res := string{
		str: unsafe { malloc_string_buffer(len + 1) }
		len: len
	}
	unsafe {
		vmemcpy_unchecked(res.str, s.str + start, len)
		res.str[len] = 0
	}
	return res
}

@[noinline; noreturn]
fn (s string) substr_panic(start int, end int) {
	panic('substr(' + impl_i64_to_string(start) + ', ' + impl_i64_to_string(end) +
		') out of bounds (len=' + impl_i64_to_string(s.len) + ') s=' + s)
}

// substr_borrowed supplies the checked, non-owning view used by addressed ranges.
@[inline]
fn (s string) substr_borrowed(start int, _end int) string {
	end := if _end == max_i64 || _end == max_i32 { s.len } else { _end }
	$if !no_bounds_checking {
		if start > end || start > s.len || end > s.len || start < 0 || end < 0 {
			s.substr_panic(start, end)
		}
	}
	$if checked_unsafe ? {
		// The length may be torn: anchor the borrowed view in the allocation.
		if end > start {
			cu_checked_index(s.str, i64(start), 1)
			cu_checked_index(s.str, i64(end - 1), 1)
		}
	}
	return string{
		str:    unsafe { s.str + start }
		len:    end - start
		is_lit: 1
	}
}

// substr_unsafe works like substr(), but doesn't copy (allocate) the substring
@[direct_array_access]
pub fn (s string) substr_unsafe(start int, _end int) string {
	end := if _end == 2147483647 { s.len } else { _end } // max_int
	len := end - start
	return string{
		str:    unsafe { s.str + start }
		len:    len
		is_lit: s.is_lit
	}
}

// substr_or returns substr(start, end) if bounds are valid, otherwise returns fallback.
// Used by the native backend for `s[start..end] or { fallback }` expressions.
@[direct_array_access]
pub fn (s string) substr_or(start int, _end int, fallback string) string {
	end := if _end == max_i64 || _end == max_i32 { s.len } else { _end }
	if start < 0 || start > end || end > s.len {
		return fallback
	}
	return s.substr(start, end)
}

// version of `substr()` that is used in `a[start..end] or {`
// return an error when the index is out of range
@[direct_array_access]
pub fn (s string) substr_with_check(start int, _end int) !string {
	// WARNNING: The is a temp solution for bootstrap!
	end := if _end == max_i64 || _end == max_i32 { s.len } else { _end } // max_int
	if start > end || start > s.len || end > s.len || start < 0 || end < 0 {
		return error('substr(' + impl_i64_to_string(start) + ', ' + impl_i64_to_string(end) +
			') out of bounds (len=' + impl_i64_to_string(s.len) + ')')
	}
	$if checked_unsafe ? {
		// The length may be torn: anchor the copied range in the allocation.
		if end > start {
			cu_checked_index(s.str, i64(start), 1)
			cu_checked_index(s.str, i64(end - 1), 1)
		}
	}
	len := end - start
	if len == s.len {
		return s.clone()
	}
	mut res := string{
		str: unsafe { malloc_string_buffer(len + 1) }
		len: len
	}
	unsafe {
		vmemcpy_unchecked(res.str, s.str + start, len)
		res.str[len] = 0
	}
	return res
}

// substr_ni returns the string between index positions `start` and `end` allowing negative indexes
// This function always return a valid string.
@[direct_array_access]
pub fn (s string) substr_ni(_start int, _end int) string {
	mut start := _start
	// WARNNING: The is a temp solution for bootstrap!
	mut end := if _end == max_i64 || _end == max_i32 { s.len } else { _end }

	// borders math
	if start < 0 {
		start = s.len + start
		if start < 0 {
			start = 0
		}
	}

	if end < 0 {
		end = s.len + end
		if end < 0 {
			end = 0
		}
	}
	if end >= s.len {
		end = s.len
	}

	if start > s.len || end < start {
		return ''
	}

	len := end - start

	// string copy
	mut res := string{
		str: unsafe { malloc_string_buffer(len + 1) }
		len: len
	}
	unsafe {
		vmemcpy_unchecked(res.str, s.str + start, len)
		res.str[len] = 0
	}
	return res
}

// index_ returns the position of the first character of the input string.
// It will return `-1` if the input string can't be found, or `0` for an empty input string.
@[direct_array_access; inline]
pub fn (s string) index_(p string) int {
	if p.len == 0 {
		return 0
	}
	if p.len > s.len || is_null_page_ptr(s.str) || is_null_page_ptr(p.str) {
		return -1
	}
	if p.len == 1 {
		return string_index_byte(s.str, s.len, unsafe { p.str[0] })
	}
	return s.index_multibyte(p)
}

@[direct_array_access]
fn (s string) index_multibyte(p string) int {
	if p.len > max_direct_index_needle_len {
		return s.index_long(p)
	}
	if p.len == 2 {
		return s.index_two_bytes(p)
	}
	// Short needles: scanning for the first byte and comparing the rest in place
	// needs no prefix table, and costs at most p.len compares per position.
	first := unsafe { p.str[0] }
	last_start := s.len - p.len
	for i := 0; i <= last_start; i++ {
		if unsafe { s.str[i] } != first {
			next := string_index_byte(unsafe { s.str + i + 1 }, last_start - i, first)
			if next < 0 {
				return -1
			}
			i += next + 1
		}
		// The first byte already matched; compare only the remaining bytes.
		if string_bytes_equal(unsafe { s.str + i + 1 }, unsafe { p.str + 1 }, p.len - 1) {
			return i
		}
	}
	return -1
}

@[direct_array_access]
fn (s string) index_two_bytes(p string) int {
	return string_index_pair(s.str, s.len, unsafe { p.str[0] }, unsafe { p.str[1] })
}

// Needles up to this length are searched directly; longer ones by index_long,
// which stays linear in `s.len` whatever the needle.
const max_direct_index_needle_len = 16

// index_long finds a needle longer than max_direct_index_needle_len. It skips
// with memchr to the positions where the rarest-looking byte of the needle
// matches, and compares the needle there. Long needles usually start with a
// space, a newline or a common letter, which would stop the skip every few
// bytes. Once the compares cost more than the bytes they skipped, KMP finishes
// the search, so a needle that matches almost everywhere stays linear.
@[direct_array_access]
fn (s string) index_long(p string) int {
	mut anchor := 0
	mut anchor_rank := string_search_byte_rank(unsafe { p.str[0] })
	for k := 1; k < p.len && anchor_rank > 0; k++ {
		rank := string_search_byte_rank(unsafe { p.str[k] })
		if rank < anchor_rank {
			anchor = k
			anchor_rank = rank
		}
	}
	anchor_byte := unsafe { p.str[anchor] }
	last_start := s.len - p.len
	mut start := 0
	mut compared := 0
	for start <= last_start {
		// A match at `start` has the anchor byte at `start + anchor`.
		next := string_index_byte(unsafe { s.str + start + anchor }, last_start - start + 1,
			anchor_byte)
		if next < 0 {
			return -1
		}
		start += next
		if string_bytes_equal(unsafe { s.str + start }, p.str, p.len) {
			return start
		}
		compared += p.len
		if compared > 2 * start + 4096 {
			rest := unsafe { tos(s.str + start + 1, s.len - start - 1) }
			i := rest.index_kmp(p)
			return if i < 0 { -1 } else { start + 1 + i }
		}
		start++
	}
	return -1
}

// string_search_byte_rank orders bytes by how often they occur in text and
// source code: 0 for the rare ones, 3 for whitespace.
@[inline]
fn string_search_byte_rank(c u8) int {
	if c == ` ` || c == `\n` || c == `\t` || c == `\r` {
		return 3
	}
	if c >= `a` && c <= `z` {
		return 2
	}
	if c == `_` || c == `(` || c == `)` || c == `;` || c == `,` || c == `.` || c == `*`
		|| c == `=` || c == `"` || c == `'` {
		return 1
	}
	return 0
}

// index returns the position of the first character of the first occurrence of the `needle` string in `s`.
// It will return `none` if the `needle` string can't be found in `s`.
// An empty needle is found at position `0`, including in an empty `s`.
pub fn (s string) index(p string) ?int {
	idx := s.index_(p)
	if idx == -1 {
		return none
	}
	return idx
}

// last_index returns the position of the first character of the *last* occurrence of the `needle` string in `s`.
// An empty needle is found at position `s.len`, including in an empty `s`.
@[inline]
pub fn (s string) last_index(needle string) ?int {
	idx := s.index_last_(needle)
	if idx == -1 {
		return none
	}
	return idx
}

const kmp_stack_buffer_size = 20

// index_kmp does KMP search inside the string `s` for the needle `p`.
// It returns the first found index where the string `p` is found.
// It returns -1, when the needle `p` is not present in `s`.
@[direct_array_access; manualfree]
fn (s string) index_kmp(p string) int {
	if p.len > s.len {
		return -1
	}
	mut stack_prefixes := [kmp_stack_buffer_size]int{}
	mut p_prefixes := unsafe { &stack_prefixes[0] }
	if p.len > kmp_stack_buffer_size {
		p_prefixes = unsafe { &int(vcalloc(p.len * int(sizeof(int)))) }
	}
	defer {
		if p.len > kmp_stack_buffer_size {
			unsafe { free(p_prefixes) }
		}
	}
	mut j := 0
	for i := 1; i < p.len; i++ {
		for unsafe { p.str[j] != p.str[i] } && j > 0 {
			j = unsafe { p_prefixes[j - 1] }
		}
		if unsafe { p.str[j] == p.str[i] } {
			j++
		}
		unsafe {
			p_prefixes[i] = j
		}
	}
	j = 0
	for i in 0 .. s.len {
		for unsafe { p.str[j] != s.str[i] } && j > 0 {
			j = unsafe { p_prefixes[j - 1] }
		}
		if unsafe { p.str[j] == s.str[i] } {
			j++
		}
		if j == p.len {
			return i - p.len + 1
		}
	}
	return -1
}

// index_any returns the position of any of the characters in the input string - if found.
pub fn (s string) index_any(chars string) int {
	for i, ss in s {
		for c in chars {
			if c == ss {
				return i
			}
		}
	}
	return -1
}

// index_last_ returns the position of the last occurrence of the given string `p` in `s`.
@[direct_array_access]
fn (s string) index_last_(p string) int {
	if p.len == 0 {
		return s.len
	}
	if p.len > s.len {
		return -1
	}
	if p.len == 1 {
		return s.last_index_u8(unsafe { p.str[0] })
	}
	mut end := s.len - p.len + 1
	for end > 0 {
		i := string_last_index_byte(s.str, end, unsafe { p.str[0] })
		if i < 0 {
			return -1
		}
		if string_bytes_equal(unsafe { s.str + i }, p.str, p.len) {
			return i
		}
		end = i
	}
	return -1
}

// index_after returns the position of the input string, starting search from `start` position.
@[direct_array_access]
pub fn (s string) index_after(p string, start int) ?int {
	i := s.index_after_(p, start)
	if i < 0 {
		return none
	}
	return i
}

// index_after_ returns the position of the input string, starting search from `start` position.
@[direct_array_access]
pub fn (s string) index_after_(p string, start int) int {
	mut strt := start
	if start < 0 {
		strt = 0
	}
	if strt >= s.len {
		return -1
	}
	if p.len > s.len - strt {
		return -1
	}
	// Borrow only the remaining bytes; the search never examines the backing tail.
	remaining := unsafe { tos(s.str + strt, s.len - strt) }
	i := remaining.index_(p)
	return if i < 0 { -1 } else { strt + i }
}

// index_u8 returns the index of byte `c` if found in the string.
// index_u8 returns -1 if the byte can not be found.
@[direct_array_access; inline]
pub fn (s string) index_u8(c u8) int {
	return string_index_byte(s.str, s.len, c)
}

// last_index_u8 returns the index of the last occurrence of byte `c` if it was found in the string.
@[direct_array_access; inline]
pub fn (s string) last_index_u8(c u8) int {
	return string_last_index_byte(s.str, s.len, c)
}

// count returns the number of occurrences of `substr` in the string.
// count returns -1 if no `substr` could be found.
@[direct_array_access]
pub fn (s string) count(substr string) int {
	if s.len == 0 || substr.len == 0 {
		return 0
	}
	if substr.len > s.len {
		return 0
	}

	mut n := 0

	if substr.len == 1 {
		target := substr[0]

		for letter in s {
			if letter == target {
				n++
			}
		}

		return n
	}

	mut i := 0
	for {
		i = s.index_after_(substr, i)
		if i == -1 {
			return n
		}
		i += substr.len
		n++
	}
	return 0 // TODO: can never get here - v doesn't know that
}

// contains_u8 returns `true` if the string contains the byte value `x`.
// See also: [`string.index_u8`](#string.index_u8) , to get the index of the byte as well.
@[inline]
pub fn (s string) contains_u8(x u8) bool {
	return string_contains_byte(s.str, s.len, x)
}

// contains returns `true` if the string contains `substr`.
// See also: [`string.index`](#string.index)
@[inline]
pub fn (s string) contains(substr string) bool {
	if substr.len == 0 {
		return true
	}
	if substr.len == 1 {
		return s.contains_u8(unsafe { substr.str[0] })
	}
	return s.index_(substr) != -1
}

// contains_any returns `true` if the string contains any chars in `chars`.
pub fn (s string) contains_any(chars string) bool {
	for c in chars {
		if s.contains_u8(c) {
			return true
		}
	}
	return false
}

// contains_only returns `true`, if the string contains only the characters in `chars`.
pub fn (s string) contains_only(chars string) bool {
	if chars.len == 0 {
		return false
	}
	for ch in s {
		mut res := 0
		for i := 0; i < chars.len && res == 0; i++ {
			res += int(ch == unsafe { chars.str[i] })
		}
		if res == 0 {
			return false
		}
	}
	return true
}

// contains_any_substr returns `true` if the string contains any of the strings in `substrs`.
pub fn (s string) contains_any_substr(substrs []string) bool {
	if substrs.len == 0 {
		return true
	}
	for sub in substrs {
		if s.contains(sub) {
			return true
		}
	}
	return false
}

// starts_with returns `true` if the string starts with `p`.
@[direct_array_access; inline]
pub fn (s string) starts_with(p string) bool {
	if p.len > s.len || is_null_page_ptr(s.str) || is_null_page_ptr(p.str) {
		return false
	}
	return string_content_equal(s.str, p.str, p.len)
}

// ends_with returns `true` if the string ends with `p`.
@[direct_array_access; inline]
pub fn (s string) ends_with(p string) bool {
	if p.len > s.len || is_null_page_ptr(s.str) || is_null_page_ptr(p.str) {
		return false
	}
	return string_content_equal(unsafe { s.str + s.len - p.len }, p.str, p.len)
}

// to_lower_ascii returns the string in all lowercase characters.
// It is faster than `s.to_lower()`, but works only when the input
// string `s` is composed *entirely* from ASCII characters.
// Use `s.to_lower()` instead, if you are not sure.
@[direct_array_access]
pub fn (s string) to_lower_ascii() string {
	unsafe {
		mut b := malloc_string_buffer(s.len + 1)
		mut i := 0
		$if @BACKEND == 'c' {
			// The word loop needs an optimizing C compiler to pay off; tcc's
			// per-byte code is slow enough that it wins there too.
			$if prod || tinyc {
				for ; i + 8 <= s.len; i += 8 {
					mut w := u64(0)
					vmemcpy(&w, s.str + i, 8)
					if w & 0x8080808080808080 != 0 {
						// The word tricks assume ASCII bytes; finish mixed data bytewise.
						break
					}
					// For ASCII bytes the per-byte additions cannot carry into a
					// neighbour: 0x80 marks each byte in 'A'..'Z'.
					hi := (w + 0x3f3f3f3f3f3f3f3f) & 0x8080808080808080
					lo := (w + 0x2525252525252525) & 0x8080808080808080
					out := w + ((hi & ~lo) >> 2)
					// b need not be 8-byte aligned (e.g. under -prealloc), so store via vmemcpy.
					vmemcpy(b + i, &out, 8)
				}
			}
		}
		for ; i < s.len; i++ {
			if s.str[i] >= `A` && s.str[i] <= `Z` {
				b[i] = s.str[i] + 32
			} else {
				b[i] = s.str[i]
			}
		}
		b[s.len] = 0
		return tos(b, s.len)
	}
}

// to_lower_ascii_eq reports whether `s.to_lower_ascii() == a` without allocating the lowered
// string. Only `s` is lowered. The compiler lowers that comparison to this call.
@[direct_array_access]
fn (s string) to_lower_ascii_eq(a string) bool {
	if s.len != a.len {
		return false
	}
	for i in 0 .. s.len {
		mut c := s[i]
		if c >= `A` && c <= `Z` {
			c += 32
		}
		if c != a[i] {
			return false
		}
	}
	return true
}

// to_lower returns the string in all lowercase characters.
// Example: assert 'Hello V'.to_lower() == 'hello v'
@[direct_array_access]
pub fn (s string) to_lower() string {
	if s.is_pure_ascii() {
		return s.to_lower_ascii()
	}
	mut runes := s.runes()
	for i in 0 .. runes.len {
		runes[i] = runes[i].to_lower()
	}
	return runes.string()
}

// is_lower returns `true` if all ASCII letters in the string are lowercase,
// and the string contains at least one lowercase ASCII letter.
// It only works when the input is composed entirely from ASCII characters.
// Example: assert 'hello developer'.is_lower() == true
@[direct_array_access]
pub fn (s string) is_lower() bool {
	if s == '' {
		return false
	}
	mut has_lower := false
	for i in 0 .. s.len {
		if s[i] >= `A` && s[i] <= `Z` {
			return false
		}
		if s[i] >= `a` && s[i] <= `z` {
			has_lower = true
		}
	}
	return has_lower
}

// to_upper_ascii returns the string in all UPPERCASE characters.
// It is faster than `s.to_upper()`, but works only when the input
// string `s` is composed *entirely* from ASCII characters.
// Use `s.to_upper()` instead, if you are not sure.
@[direct_array_access]
pub fn (s string) to_upper_ascii() string {
	unsafe {
		mut b := malloc_string_buffer(s.len + 1)
		mut i := 0
		$if @BACKEND == 'c' {
			// The word loop needs an optimizing C compiler to pay off; tcc's
			// per-byte code is slow enough that it wins there too.
			$if prod || tinyc {
				for ; i + 8 <= s.len; i += 8 {
					mut w := u64(0)
					vmemcpy(&w, s.str + i, 8)
					if w & 0x8080808080808080 != 0 {
						// The word tricks assume ASCII bytes; finish mixed data bytewise.
						break
					}
					// For ASCII bytes the per-byte additions cannot carry into a
					// neighbour: 0x80 marks each byte in 'a'..'z'.
					hi := (w + 0x1f1f1f1f1f1f1f1f) & 0x8080808080808080
					lo := (w + 0x0505050505050505) & 0x8080808080808080
					out := w - ((hi & ~lo) >> 2)
					// b need not be 8-byte aligned (e.g. under -prealloc), so store via vmemcpy.
					vmemcpy(b + i, &out, 8)
				}
			}
		}
		for ; i < s.len; i++ {
			if s.str[i] >= `a` && s.str[i] <= `z` {
				b[i] = s.str[i] - 32
			} else {
				b[i] = s.str[i]
			}
		}
		b[s.len] = 0
		return tos(b, s.len)
	}
}

// to_upper returns the string in all uppercase characters.
// Example: assert 'Hello V'.to_upper() == 'HELLO V'
@[direct_array_access]
pub fn (s string) to_upper() string {
	if s.is_pure_ascii() {
		return s.to_upper_ascii()
	}
	mut runes := s.runes()
	for i in 0 .. runes.len {
		runes[i] = runes[i].to_upper()
	}
	return runes.string()
}

// is_upper returns `true` if all ASCII letters in the string are uppercase,
// and the string contains at least one uppercase ASCII letter.
// It only works when the input is composed entirely from ASCII characters.
// See also: [`u8.is_capital`](#u8.is_capital)
// Example: assert 'HELLO V'.is_upper() == true
@[direct_array_access]
pub fn (s string) is_upper() bool {
	if s == '' {
		return false
	}
	mut has_upper := false
	for i in 0 .. s.len {
		if s[i] >= `a` && s[i] <= `z` {
			return false
		}
		if s[i] >= `A` && s[i] <= `Z` {
			has_upper = true
		}
	}
	return has_upper
}

// capitalize returns the string with the first character capitalized.
// Example: assert 'hello'.capitalize() == 'Hello'
@[direct_array_access]
pub fn (s string) capitalize() string {
	if s.len == 0 {
		return ''
	}
	if s.len == 1 {
		return s[0].ascii_str().to_upper()
	}
	r := s.runes()
	letter := r[0].str()
	uletter := letter.to_upper()
	rrest := r[1..]
	srest := rrest.string()
	res := uletter + srest
	return res
}

// uncapitalize returns the string with the first character uncapitalized.
// Example: assert 'Hello, Bob!'.uncapitalize() == 'hello, Bob!'
@[direct_array_access]
pub fn (s string) uncapitalize() string {
	if s.len == 0 {
		return ''
	}
	if s.len == 1 {
		return s[0].ascii_str().to_lower()
	}
	r := s.runes()
	letter := r[0].str()
	lletter := letter.to_lower()
	rrest := r[1..]
	srest := rrest.string()
	res := lletter + srest
	return res
}

// is_capital returns `true`, if the first character in the string `s`,
// is a capital letter, and the rest are NOT.
// Example: assert 'Hello'.is_capital() == true
// Example: assert 'HelloWorld'.is_capital() == false
@[direct_array_access]
pub fn (s string) is_capital() bool {
	if s.len == 0 || !(s[0] >= `A` && s[0] <= `Z`) {
		return false
	}
	for i in 1 .. s.len {
		if s[i] >= `A` && s[i] <= `Z` {
			return false
		}
	}
	return true
}

// starts_with_capital returns `true`, if the first character in the string `s`,
// is a capital letter, even if the rest are not.
// Example: assert 'Hello'.starts_with_capital() == true
// Example: assert 'Hello. World.'.starts_with_capital() == true
@[direct_array_access]
pub fn (s string) starts_with_capital() bool {
	if s.len == 0 || !s[0].is_capital() {
		return false
	}
	return true
}

// title returns the string with each word capitalized.
// Example: assert 'hello v developer'.title() == 'Hello V Developer'
pub fn (s string) title() string {
	words := s.split(' ')
	mut tit := []string{}
	for word in words {
		tit << word.capitalize()
	}
	title := tit.join(' ')
	return title
}

// is_title returns true if the string has at least one word and all words are capitalized.
// Words are separated by one or more spaces, as in the output of `title`.
// Example: assert 'Hello V Developer'.is_title() == true
pub fn (s string) is_title() bool {
	words := s.split(' ')
	mut has_word := false
	for word in words {
		if word == '' {
			continue
		}
		if !word.is_capital() {
			return false
		}
		has_word = true
	}
	return has_word
}

// find_between returns the string found between `start` string and `end` string.
// Example: assert 'hey [man] how you doin'.find_between('[', ']') == 'man'
pub fn (s string) find_between(start string, end string) string {
	start_pos := s.index_(start)
	if start_pos == -1 || start.len == 0 {
		return ''
	}
	// First get everything to the right of 'start'
	val := s[start_pos + start.len..]
	end_pos := val.index_(end)
	if end_pos == -1 {
		return ''
	}
	return val[..end_pos]
}

// trim_space strips any of ` `, `\n`, `\t`, `\v`, `\f`, `\r` from the start and end of the string.
// Example: assert ' Hello V '.trim_space() == 'Hello V'
@[inline]
pub fn (s string) trim_space() string {
	return s.trim(' \n\t\v\f\r')
}

// trim_space_eq reports whether `s.trim_space() == a` without allocating the trimmed string.
// The compiler lowers that comparison to this call.
@[direct_array_access]
fn (s string) trim_space_eq(a string) bool {
	mut start := 0
	mut end := s.len
	// `\t`, `\n`, `\v`, `\f` and `\r` are the consecutive bytes 9 to 13.
	for start < end && (s[start] == ` ` || (s[start] >= `\t` && s[start] <= `\r`)) {
		start++
	}
	for end > start && (s[end - 1] == ` ` || (s[end - 1] >= `\t` && s[end - 1] <= `\r`)) {
		end--
	}
	if end - start != a.len {
		return false
	}
	return a.len == 0 || unsafe { vmemcmp(s.str + start, a.str, a.len) } == 0
}

// trim_space_left strips any of ` `, `\n`, `\t`, `\v`, `\f`, `\r` from the start of the string.
// Example: assert ' Hello V '.trim_space_left() == 'Hello V '
@[inline]
pub fn (s string) trim_space_left() string {
	return s.trim_left(' \n\t\v\f\r')
}

// trim_space_right strips any of ` `, `\n`, `\t`, `\v`, `\f`, `\r` from the end of the string.
// Example: assert ' Hello V '.trim_space_right() == ' Hello V'
@[inline]
pub fn (s string) trim_space_right() string {
	return s.trim_right(' \n\t\v\f\r')
}

// trim strips any of the characters given in `cutset` from the start and end of the string.
// The remaining bytes are preserved even if they contain invalid UTF-8.
// Example: assert ' ffHello V ffff'.trim(' f') == 'Hello V'
pub fn (s string) trim(cutset string) string {
	if s == '' || cutset == '' {
		return s.clone()
	}
	if cutset.is_pure_ascii() {
		return s.trim_chars(cutset, .trim_both)
	} else {
		return s.trim_runes(cutset, .trim_both)
	}
}

// trim_indexes gets the new start and end indices of a string when any of the characters given in `cutset` were stripped from the start and end of the string. Should be used as an input to `substr()`. If the string contains only the characters in `cutset`, both values returned are zero.
// Example: left, right := '-hi-'.trim_indexes('-'); assert left == 1; assert right == 3
@[direct_array_access]
pub fn (s string) trim_indexes(cutset string) (int, int) {
	mut pos_left := 0
	mut pos_right := s.len - 1
	mut cs_match := true
	for pos_left < s.len && pos_right >= 0 && cs_match {
		cs_match = false
		for cs in cutset {
			if s[pos_left] == cs {
				pos_left++
				cs_match = true
				break
			}
		}
		for cs in cutset {
			if s[pos_right] == cs {
				pos_right--
				cs_match = true
				break
			}
		}
		if pos_left > pos_right {
			return 0, 0
		}
	}
	return pos_left, pos_right + 1
}

enum TrimMode {
	trim_left
	trim_right
	trim_both
}

@[direct_array_access]
fn (s string) trim_chars(cutset string, mode TrimMode) string {
	mut pos_left := 0
	mut pos_right := s.len - 1
	mut cs_match := true
	for pos_left < s.len && pos_right >= 0 && cs_match {
		cs_match = false
		if mode in [.trim_left, .trim_both] {
			for cs in cutset {
				if s[pos_left] == cs {
					pos_left++
					cs_match = true
					break
				}
			}
		}
		if mode in [.trim_right, .trim_both] {
			for cs in cutset {
				if s[pos_right] == cs {
					pos_right--
					cs_match = true
					break
				}
			}
		}
		if pos_left > pos_right {
			return ''
		}
	}
	return s.substr(pos_left, pos_right + 1)
}

@[direct_array_access]
fn (s string) trim_runes(cutset string, mode TrimMode) string {
	// Decode like `runes()`, but keep where each rune starts, so the result can be cut
	// from `s` itself: rebuilding it from runes would turn invalid UTF-8 into U+FFFD.
	mut s_runes := []rune{cap: s.len}
	mut starts := []int{cap: s.len}
	for i := 0; i < s.len; {
		r, char_len := utf8_decode_rune(unsafe { &s.str[i] }, s.len - i)
		s_runes << r
		starts << i
		i += if char_len > 0 { char_len } else { 1 }
	}
	cs_runes := cutset.runes()
	mut pos_left := 0
	mut pos_right := s_runes.len - 1
	mut cs_match := true
	for pos_left < s_runes.len && pos_right >= 0 && cs_match {
		cs_match = false
		if mode in [.trim_left, .trim_both] {
			for cs in cs_runes {
				if s_runes[pos_left] == cs {
					pos_left++
					cs_match = true
					break
				}
			}
		}
		if mode in [.trim_right, .trim_both] {
			for cs in cs_runes {
				if s_runes[pos_right] == cs {
					pos_right--
					cs_match = true
					break
				}
			}
		}
		if pos_left > pos_right {
			return ''
		}
	}
	end := if pos_right + 1 < starts.len { starts[pos_right + 1] } else { s.len }
	return s.substr(starts[pos_left], end)
}

// trim_left strips any of the characters given in `cutset` from the left of the string.
// The remaining bytes are preserved even if they contain invalid UTF-8.
// Example: assert 'd Hello V developer'.trim_left(' d') == 'Hello V developer'
@[direct_array_access]
pub fn (s string) trim_left(cutset string) string {
	if s == '' || cutset == '' {
		return s.clone()
	}
	if cutset.is_pure_ascii() {
		return s.trim_chars(cutset, .trim_left)
	} else {
		return s.trim_runes(cutset, .trim_left)
	}
}

// trim_right strips any of the characters given in `cutset` from the right of the string.
// The remaining bytes are preserved even if they contain invalid UTF-8.
// Example: assert ' Hello V d'.trim_right(' d') == ' Hello V'
@[direct_array_access]
pub fn (s string) trim_right(cutset string) string {
	if s.len < 1 || cutset.len < 1 {
		return s.clone()
	}
	if cutset.len == 1 {
		cut := cutset[0]
		mut pos_right := s.len - 1
		for pos_right >= 0 && s[pos_right] == cut {
			pos_right--
		}
		if pos_right < 0 {
			return ''
		}
		return s.substr(0, pos_right + 1)
	}
	if cutset.len == 2 && cutset.is_pure_ascii() {
		cut0 := cutset[0]
		cut1 := cutset[1]
		mut pos_right := s.len - 1
		for pos_right >= 0 && (s[pos_right] == cut0 || s[pos_right] == cut1) {
			pos_right--
		}
		if pos_right < 0 {
			return ''
		}
		return s.substr(0, pos_right + 1)
	}
	if cutset.is_pure_ascii() {
		return s.trim_chars(cutset, .trim_right)
	} else {
		return s.trim_runes(cutset, .trim_right)
	}
}

// trim_string_left strips `str` from the start of the string.
// Example: assert 'WorldHello V'.trim_string_left('World') == 'Hello V'
pub fn (s string) trim_string_left(str string) string {
	if s.starts_with(str) {
		return s[str.len..]
	}
	return s.clone()
}

// trim_string_right strips `str` from the end of the string.
// Example: assert 'Hello VWorld'.trim_string_right('World') == 'Hello V'
pub fn (s string) trim_string_right(str string) string {
	if s.ends_with(str) {
		return s[..s.len - str.len]
	}
	return s.clone()
}

// compare_strings returns `-1` if `a < b`, `1` if `a > b` else `0`.
pub fn compare_strings(a &string, b &string) int {
	return match true {
		a < b { -1 }
		a > b { 1 }
		else { 0 }
	}
}

// compare_strings_by_len returns `-1` if `a.len < b.len`, `1` if `a.len > b.len` else `0`.
fn compare_strings_by_len(a &string, b &string) int {
	return match true {
		a.len < b.len { -1 }
		a.len > b.len { 1 }
		else { 0 }
	}
}

// compare_lower_strings returns the same as compare_strings but converts `a` and `b` to lower case before comparing.
fn compare_lower_strings(a &string, b &string) int {
	aa := a.to_lower()
	bb := b.to_lower()
	return compare_strings(&aa, &bb)
}

// sort_ignore_case sorts the string array using case insensitive comparing.
@[inline]
pub fn (mut s []string) sort_ignore_case() {
	s.sort_with_compare(compare_lower_strings)
}

// sort_by_len sorts the string array by each string's `.len` length.
@[inline]
pub fn (mut s []string) sort_by_len() {
	s.sort_with_compare(compare_strings_by_len)
}

// str returns a copy of the string
@[inline]
pub fn (s string) str() string {
	return s.clone()
}

// at returns the byte at index `idx`.
// Example: assert 'ABC'.at(1) == u8(`B`)
@[markused]
fn (s string) at(idx int) u8 {
	$if !no_bounds_checking {
		if _unlikely_(idx < 0 || idx >= s.len) {
			panic_n2('string index out of range(idx,s.len):', idx, s.len)
		}
	}
	$if checked_unsafe ? {
		mut result := u8(0)
		addr := cu_checked_offset(s.str, u64(idx), 1, false)
		unsafe { vmemcpy(&result, addr, 1) }
		return result
	}
	return unsafe { s.str[idx] }
}

@[markused]
fn (s string) at_i64(idx i64) u8 {
	$if !no_bounds_checking {
		if _unlikely_(idx < 0 || idx >= i64(s.len)) {
			panic_n2('string index out of range(idx,s.len):', idx, s.len)
		}
	}
	$if checked_unsafe ? {
		mut result := u8(0)
		addr := cu_checked_offset(s.str, u64(idx), 1, false)
		unsafe { vmemcpy(&result, addr, 1) }
		return result
	}
	return unsafe { s.str[int(idx)] }
}

@[markused]
fn (s string) at_u64(idx u64) u8 {
	$if !no_bounds_checking {
		if _unlikely_(idx >= u64(s.len)) {
			panic('string index out of range(idx,s.len): ' + idx.str() + ', ' +
				impl_i64_to_string(s.len))
		}
	}
	$if checked_unsafe ? {
		mut result := u8(0)
		addr := cu_checked_offset(s.str, idx, 1, false)
		unsafe { vmemcpy(&result, addr, 1) }
		return result
	}
	return unsafe { s.str[int(idx)] }
}

@[markused]
fn (s string) at_ni(idx int) u8 {
	return s.at(v_ni_index(idx, s.len))
}

// version of `at()` that is used in `a[i] or {`
// return an error when the index is out of range
fn (s string) at_with_check(idx int) ?u8 {
	if idx < 0 || idx >= s.len {
		return none
	}
	$if checked_unsafe ? {
		mut result := u8(0)
		addr := cu_checked_offset(s.str, u64(idx), 1, false)
		unsafe { vmemcpy(&result, addr, 1) }
		return result
	}
	unsafe {
		return s.str[idx]
	}
}

$if !v3_backend ? {
	@[markused]
	fn (s string) at_with_check_i64(idx i64) ?u8 {
		if idx < 0 || idx >= i64(s.len) {
			return none
		}
		$if checked_unsafe ? {
			mut result := u8(0)
			addr := cu_checked_offset(s.str, u64(idx), 1, false)
			unsafe { vmemcpy(&result, addr, 1) }
			return result
		}
		unsafe {
			return s.str[int(idx)]
		}
	}

	@[markused]
	fn (s string) at_with_check_u64(idx u64) ?u8 {
		if idx >= u64(s.len) {
			return none
		}
		$if checked_unsafe ? {
			mut result := u8(0)
			addr := cu_checked_offset(s.str, idx, 1, false)
			unsafe { vmemcpy(&result, addr, 1) }
			return result
		}
		unsafe {
			return s.str[int(idx)]
		}
	}

	@[markused]
	fn (s string) at_with_check_ni(idx int) ?u8 {
		return s.at_with_check(v_ni_index(idx, s.len))
	}
}

// Check if a string is an octal value. Returns 'true' if it is, or 'false' if it is not
@[direct_array_access]
pub fn (str string) is_oct() bool {
	mut i := 0

	if str.len == 0 {
		return false
	}

	if str[i] == `0` {
		i++
	} else if str[i] == `-` || str[i] == `+` {
		i++

		if i < str.len && str[i] == `0` {
			i++
		} else {
			return false
		}
	} else {
		return false
	}

	if i < str.len && (str[i] == `o` || str[i] == `O`) {
		i++
	} else {
		return false
	}

	if i == str.len {
		return false
	}

	for i < str.len {
		if str[i] < `0` || str[i] > `7` {
			return false
		}
		i++
	}

	return true
}

// is_bin returns `true` if the string is a binary value.
@[direct_array_access]
pub fn (str string) is_bin() bool {
	mut i := 0

	if str.len == 0 {
		return false
	}

	if str[i] == `0` {
		i++
	} else if str[i] == `-` || str[i] == `+` {
		i++

		if i < str.len && str[i] == `0` {
			i++
		} else {
			return false
		}
	} else {
		return false
	}

	if i < str.len && (str[i] == `b` || str[i] == `B`) {
		i++
	} else {
		return false
	}

	if i == str.len {
		return false
	}

	for i < str.len {
		if str[i] < `0` || str[i] > `1` {
			return false
		}
		i++
	}

	return true
}

// is_hex returns 'true' if the string is a hexadecimal value.
@[direct_array_access]
pub fn (str string) is_hex() bool {
	mut i := 0

	if str.len == 0 {
		return false
	}

	if str[i] == `0` {
		i++
	} else if str[i] == `-` || str[i] == `+` {
		i++

		if i < str.len && str[i] == `0` {
			i++
		} else {
			return false
		}
	} else {
		return false
	}

	if i < str.len && (str[i] == `x` || str[i] == `X`) {
		i++
	} else {
		return false
	}

	if i == str.len {
		return false
	}

	for i < str.len {
		// TODO: remove this workaround for v2's parser
		// vfmt off
		if (str[i] < `0` || str[i] > `9`)
		    && ((str[i] < `a` || str[i] > `f`) && (str[i] < `A` || str[i] > `F`)) {
			return false
		}
		// vfmt on
		i++
	}

	return true
}

// Check if a string is an integer value. Returns 'true' if it is, or 'false' if it is not
@[direct_array_access]
pub fn (str string) is_int() bool {
	mut i := 0

	if str.len == 0 {
		return false
	}

	if (str[i] != `-` && str[i] != `+`) && (!str[i].is_digit()) {
		return false
	} else {
		i++
	}

	if i == str.len && (!str[i - 1].is_digit()) {
		return false
	}

	for i < str.len {
		if str[i] < `0` || str[i] > `9` {
			return false
		}
		i++
	}

	return true
}

// is_space returns `true` if the byte is a white space character.
// The following list is considered white space characters: ` `, `\t`, `\n`, `\v`, `\f`, `\r`, 0x85, 0xa0
// Example: assert u8(` `).is_space() == true
@[inline]
pub fn (c u8) is_space() bool {
	// 0x85 is NEXT LINE (NEL)
	// 0xa0 is NO-BREAK SPACE
	return c == 32 || (c > 8 && c < 14) || c == 0x85 || c == 0xa0
}

// is_digit returns `true` if the byte is in range 0-9 and `false` otherwise.
// Example: assert u8(`9`).is_digit() == true
@[inline]
pub fn (c u8) is_digit() bool {
	return c >= `0` && c <= `9`
}

// is_hex_digit returns `true` if the byte is either in range 0-9, a-f or A-F and `false` otherwise.
// Example: assert u8(`F`).is_hex_digit() == true
@[inline]
pub fn (c u8) is_hex_digit() bool {
	return c.is_digit() || (c >= `a` && c <= `f`) || (c >= `A` && c <= `F`)
}

// is_oct_digit returns `true` if the byte is in range 0-7 and `false` otherwise.
// Example: assert u8(`7`).is_oct_digit() == true
@[inline]
pub fn (c u8) is_oct_digit() bool {
	return c >= `0` && c <= `7`
}

// is_bin_digit returns `true` if the byte is a binary digit (0 or 1) and `false` otherwise.
// Example: assert u8(`0`).is_bin_digit() == true
@[inline]
pub fn (c u8) is_bin_digit() bool {
	return c == `0` || c == `1`
}

// is_letter returns `true` if the byte is in range a-z or A-Z and `false` otherwise.
// Example: assert u8(`V`).is_letter() == true
@[inline]
pub fn (c u8) is_letter() bool {
	return (c >= `a` && c <= `z`) || (c >= `A` && c <= `Z`)
}

// is_alnum returns `true` if the byte is in range a-z, A-Z, 0-9 and `false` otherwise.
// Example: assert u8(`V`).is_alnum() == true
@[inline]
pub fn (c u8) is_alnum() bool {
	return (c >= `a` && c <= `z`) || (c >= `A` && c <= `Z`) || (c >= `0` && c <= `9`)
}

// free allows for manually freeing the memory occupied by the string
@[manualfree; unsafe]
pub fn (s &string) free() {
	$if prealloc {
		if !prealloc_heap_active() { return }
	}
	if s.is_lit == -98761234 {
		double_free_msg := unsafe { &u8(c'double string.free() detected\n') }
		double_free_msg_len := unsafe { vstrlen(double_free_msg) }
		$if freestanding {
			bare_eprint(double_free_msg, u64(double_free_msg_len))
		} $else {
			_write_buf_to_fd(1, double_free_msg, double_free_msg_len)
		}
		return
	}
	if s.is_lit == 1 || s.str == 0 {
		return
	}
	unsafe {
		// C.printf(c's: %x %s\n', s.str, s.str)
		free(s.str)
		s.str = nil
	}
	s.len = 0
	s.is_lit = -98761234
}

// before returns the contents before `sub` in the string.
// If the substring is not found, it returns the full input string.
// Example: assert '23:34:45.234'.before('.') == '23:34:45'
// Example: assert 'abcd'.before('.') == 'abcd'
// TODO: deprecate and remove either .before or .all_before
pub fn (s string) before(sub string) string {
	pos := s.index_(sub)
	if pos == -1 || sub.len == 0 {
		return s.clone()
	}
	return s[..pos]
}

// all_before returns the contents before `sub` in the string.
// If the substring is not found, it returns the full input string.
// Example: assert '23:34:45.234'.all_before('.') == '23:34:45'
// Example: assert 'abcd'.all_before('.') == 'abcd'
pub fn (s string) all_before(sub string) string {
	// TODO: remove dup method
	pos := s.index_(sub)
	if pos == -1 || sub.len == 0 {
		return s.clone()
	}
	return s[..pos]
}

// all_before_last returns the contents before the last occurrence of `sub` in the string.
// If the substring is not found, it returns the full input string.
// Example: assert '23:34:45.234'.all_before_last(':') == '23:34'
// Example: assert 'abcd'.all_before_last('.') == 'abcd'
pub fn (s string) all_before_last(sub string) string {
	pos := s.index_last_(sub)
	if pos == -1 || sub.len == 0 {
		return s.clone()
	}
	return s[..pos]
}

// all_after returns the contents after `sub` in the string.
// If the substring is not found, it returns the full input string.
// Example: assert '23:34:45.234'.all_after('.') == '234'
// Example: assert 'abcd'.all_after('z') == 'abcd'
pub fn (s string) all_after(sub string) string {
	pos := s.index_(sub)
	if pos == -1 || sub.len == 0 {
		return s.clone()
	}
	return s[pos + sub.len..]
}

// all_after_last returns the contents after the last occurrence of `sub` in the string.
// If the substring is not found, it returns the full input string.
// Example: assert '23:34:45.234'.all_after_last(':') == '45.234'
// Example: assert 'abcd'.all_after_last('z') == 'abcd'
pub fn (s string) all_after_last(sub string) string {
	pos := s.index_last_(sub)
	if pos == -1 || sub.len == 0 {
		return s.clone()
	}
	return s[pos + sub.len..]
}

// all_after_first returns the contents after the first occurrence of `sub` in the string.
// If the substring is not found, it returns the full input string.
// Example: assert '23:34:45.234'.all_after_first(':') == '34:45.234'
// Example: assert 'abcd'.all_after_first('z') == 'abcd'
pub fn (s string) all_after_first(sub string) string {
	pos := s.index_(sub)
	if pos == -1 || sub.len == 0 {
		return s.clone()
	}
	return s[pos + sub.len..]
}

// after returns the contents after the last occurrence of `sub` in the string.
// If the substring is not found, it returns the full input string.
// Example: assert '23:34:45.234'.after(':') == '45.234'
// Example: assert 'abcd'.after('z') == 'abcd'
// TODO: deprecate either .all_after_last or .after
@[inline]
pub fn (s string) after(sub string) string {
	return s.all_after_last(sub)
}

// after_char returns the contents after the first occurrence of `sub` character in the string.
// If the substring is not found, it returns the full input string.
// Example: assert '23:34:45.234'.after_char(`:`) == '34:45.234'
// Example: assert 'abcd'.after_char(`:`) == 'abcd'
pub fn (s string) after_char(sub u8) string {
	pos := s.index_u8(sub)
	if pos == -1 {
		return s.clone()
	}
	return s[pos + 1..]
}

// join joins a string array into a string using `sep` separator.
// Example: assert ['Hello','V'].join(' ') == 'Hello V'
pub fn (a []string) join(sep string) string {
	if a.len == 0 {
		return ''
	}
	mut total := u64(0)
	for i, val in a {
		if i > 0 {
			sep_len := u64(sep.len)
			if sep_len > u64(max_int - 1) - total {
				panic('string.join(): result is too large')
			}
			total += sep_len
		}
		val_len := u64(val.len)
		if val_len > u64(max_int - 1) - total {
			panic('string.join(): result is too large')
		}
		total += val_len
	}
	len := int(total)
	// Allocate enough memory
	mut res := string{
		str: unsafe { malloc_string_buffer(len + 1) }
		len: len
	}
	mut idx := 0
	for i, val in a {
		unsafe {
			vmemcpy(voidptr(res.str + idx), val.str, val.len)
			idx += val.len
		}
		// Add sep if it's not last
		if i != a.len - 1 {
			unsafe {
				vmemcpy(voidptr(res.str + idx), sep.str, sep.len)
				idx += sep.len
			}
		}
	}
	unsafe {
		res.str[res.len] = 0
	}
	return res
}

// join_lines joins a string array into a string using a `\n` newline delimiter.
@[inline]
pub fn (s []string) join_lines() string {
	return s.join('\n')
}

// reverse returns a reversed string.
// Example: assert 'Hello V'.reverse() == 'V olleH'
@[direct_array_access]
pub fn (s string) reverse() string {
	if s.len == 0 || s.len == 1 {
		return s.clone()
	}
	mut res := string{
		str: unsafe { malloc_string_buffer(s.len + 1) }
		len: s.len
	}
	for i := s.len - 1; i >= 0; i-- {
		unsafe {
			res.str[s.len - i - 1] = s[i]
		}
	}
	unsafe {
		res.str[res.len] = 0
	}
	return res
}

// limit returns a portion of the string, starting at `0` and extending for a given number of characters afterward.
// A non-positive limit returns an empty string.
// 'hello'.limit(2) => 'he'
// 'hi'.limit(10) => 'hi'
pub fn (s string) limit(max int) string {
	if max <= 0 {
		return ''
	}
	u := s.runes()
	if u.len <= max {
		return s.clone()
	}
	return u[0..max].string()
}

// hash returns an integer hash of the string.
@[ignore_overflow]
pub fn (s string) hash() int {
	mut h := u32(0)
	if h == 0 && s.len > 0 {
		for c in s {
			h = h * 31 + u32(c)
		}
	}
	return int(h)
}

// bytes returns the string converted to a byte array.
pub fn (s string) bytes() []u8 {
	if s.len == 0 {
		return []
	}
	// Every byte is copied over below, so allocate without zeroing (`len: 0, cap: n` takes
	// the uninitialized path), then expose the copied bytes.
	mut buf := []u8{cap: s.len}
	unsafe {
		vmemcpy(buf.data, s.str, s.len)
		buf.len = s.len
	}
	return buf
}

// repeat returns a new string with `count` number of copies of the string it was called on.
@[direct_array_access]
pub fn (s string) repeat(count int) string {
	if count <= 0 {
		return ''
	} else if count == 1 {
		return s.clone()
	}
	if s.len > 0 && count > (max_int - 1) / s.len {
		panic('string.repeat(): result is too large')
	}
	new_len := s.len * count
	mut ret := unsafe { malloc_string_buffer(new_len + 1) }
	if ret == nil {
		panic('string.repeat(): out of memory')
	}
	for i in 0 .. count {
		unsafe {
			vmemcpy(ret + i * s.len, s.str, s.len)
		}
	}
	unsafe {
		ret[new_len] = 0
	}
	return unsafe { ret.vstring_with_len(new_len) }
}

// fields returns a string array of the string split by `\t` and ` ` .
// Example: assert '\t\tv = v'.fields() == ['v', '=', 'v']
// Example: assert '  sss   ssss'.fields() == ['sss', 'ssss']
pub fn (s string) fields() []string {
	mut res := []string{}
	unsafe { res.flags.set(.noslices) }
	defer { unsafe { res.flags.clear(.noslices) } }
	mut word_start := 0
	mut word_len := 0
	mut is_in_word := false
	mut is_space := false
	for i, c in s {
		is_space = c in [32, 9, 10]
		if !is_space {
			word_len++
		}
		if !is_in_word && !is_space {
			word_start = i
			is_in_word = true
			continue
		}
		if is_space && is_in_word {
			res << s[word_start..word_start + word_len]
			is_in_word = false
			word_len = 0
			word_start = 0
			continue
		}
	}
	if is_in_word && word_len > 0 {
		// collect the remainder word at the end
		res << s[word_start..s.len]
	}
	return res
}

// strip_margin allows multi-line strings to be formatted in a way that removes white-space
// before a delimiter. By default `|` is used.
// Note: the delimiter has to be a byte at this time. That means surrounding
// the value in ``.
//
// See also: string.trim_indent()
//
// Example:
// ```v
// st := 'Hello there,
//        |  this is a string,
//        |  Everything before the first | is removed'.strip_margin()
//
// assert st == 'Hello there,
//   this is a string,
//   Everything before the first | is removed'
// ```
@[inline]
pub fn (s string) strip_margin() string {
	return s.strip_margin_custom(`|`)
}

// strip_margin_custom does the same as `strip_margin` but will use `del` as delimiter instead of `|`.
// The first line also drops its prefix through the delimiter, when present.
// A trailing region without a delimiter is retained, except for its final whitespace-only lines.
@[direct_array_access]
pub fn (s string) strip_margin_custom(del u8) string {
	mut sep := del
	if sep.is_space() {
		println('Warning: `strip_margin` cannot use white-space as a delimiter')
		println('    Defaulting to `|`')
		sep = `|`
	}
	// don't know how much space the resulting string will be, but the max it
	// can be is this big
	mut ret := unsafe { malloc_string_buffer(s.len + 1) }
	mut count := 0
	mut exhausted := false
	mut tail_content_end := s.len - 1
	// The first line drops everything up to its delimiter like every other
	// line does; without one it is kept whole.
	mut start := 0
	mut j := 0
	for j < s.len && s[j] != sep && s[j] != 10 && s[j] != 13 {
		j++
	}
	if j < s.len && s[j] == sep {
		start = j + 1
	}
	for i := start; i < s.len; i++ {
		if s[i] in [10, 13] {
			unsafe {
				ret[count] = s[i]
			}
			count++
			// CRLF
			if s[i] == 13 && i < s.len - 1 && s[i + 1] == 10 {
				unsafe {
					ret[count] = s[i + 1]
				}
				count++
				i++
			}
			if !exhausted {
				mut j := i + 1
				for j < s.len && s[j] != sep {
					j++
				}
				if j < s.len {
					// Keep the established removal of lines before the next delimiter.
					i = j
					continue
				}
				// Search the unmarked tail only once, even when it contains many lines.
				exhausted = true
				for tail_content_end > i && s[tail_content_end] in [u8(9), 10, 13, 32] {
					tail_content_end--
				}
			}
			if i >= tail_content_end {
				i = s.len
			}
		} else {
			unsafe {
				ret[count] = s[i]
			}
			count++
		}
	}
	unsafe {
		ret[count] = 0
		return ret.vstring_with_len(count)
	}
}

// trim_indent detects a common minimal indent of all the input lines,
// removes it from every line and also removes the first and the last
// lines if they are blank (notice difference blank vs empty).
//
// Note that blank lines do not affect the detected indent level.
//
// In case if there are non-blank lines with no leading whitespace characters
// (no indent at all) then the common indent is 0, and therefore this function
// doesn't change the indentation.
//
// Example:
// ```v
// st := '
//      Hello there,
//      this is a string,
//      all the leading indents are removed
//      and also the first and the last lines if they are blank
// '.trim_indent()
//
// assert st == 'Hello there,
// this is a string,
// all the leading indents are removed
// and also the first and the last lines if they are blank'
// ```
pub fn (s string) trim_indent() string {
	mut lines := s.split_into_lines()

	mut min_common_indent := int(max_int) // max int
	for line in lines {
		if line.is_blank() {
			continue
		}
		line_indent := line.indent_width()
		if line_indent < min_common_indent {
			min_common_indent = line_indent
		}
	}

	// trim first line if it's blank
	if lines.len > 0 && lines.first().is_blank() {
		lines = unsafe { lines[1..] }
	}

	// trim last line if it's blank
	if lines.len > 0 && lines.last().is_blank() {
		lines = unsafe { lines[..lines.len - 1] }
	}

	mut trimmed_lines := []string{cap: lines.len}

	for line in lines {
		if line.is_blank() {
			trimmed_lines << line
			continue
		}

		trimmed_lines << line[min_common_indent..]
	}

	return trimmed_lines.join('\n')
}

// indent_width returns the number of spaces or tabs at the beginning of the string.
// Example: assert '  v'.indent_width() == 2
// Example: assert '\t\tv'.indent_width() == 2
pub fn (s string) indent_width() int {
	for i, c in s {
		if !c.is_space() {
			return i
		}
	}

	return 0
}

// is_blank returns true if the string is empty or contains only white-space.
// Example: assert ' '.is_blank()
// Example: assert '\t'.is_blank()
// Example: assert 'v'.is_blank() == false
pub fn (s string) is_blank() bool {
	if s.len == 0 {
		return true
	}
	mut i := 0
	$if @BACKEND == 'c' {
		// The word loop needs an optimizing C compiler to pay off; tcc's
		// per-byte code is slow enough that it wins there too.
		$if prod || tinyc {
			space_word := u64(0x2020202020202020)
			// A word of spaces is the common case (indentation and padding).
			for ; i + 8 <= s.len; i += 8 {
				mut w := u64(0)
				unsafe { vmemcpy(&w, s.str + i, 8) }
				if w != space_word {
					break
				}
			}
		}
	}
	for ; i < s.len; i++ {
		if !s[i].is_space() {
			return false
		}
	}
	return true
}

// match_glob matches the string, with a Unix shell-style wildcard pattern.
// Note: wildcard patterns are NOT the same as regular expressions.
//   They are much simpler, and do not allow backtracking, captures, etc.
//   The special characters used in shell-style wildcards are:
// `*` - matches everything
// `?` - matches any single character
// `[seq]` - matches any of the characters in the sequence
// `[^seq]` - matches any character that is NOT in the sequence
//   Any other character in `pattern`, is matched 1:1 to the corresponding
// character in `name`, including / and \.
//   You can wrap the meta-characters in brackets too, i.e. `[?]` matches `?`
// in the string, and `[*]` matches `*` in the string.
// Example: assert 'ABCD'.match_glob('AB*')
// Example: assert 'ABCD'.match_glob('*D')
// Example: assert 'ABCD'.match_glob('*B*')
// Example: assert !'ABCD'.match_glob('AB')
@[direct_array_access]
pub fn (name string) match_glob(pattern string) bool {
	// Initial port based on https://research.swtch.com/glob.go
	// See also https://research.swtch.com/glob
	mut px := 0
	mut nx := 0
	mut next_px := 0
	mut next_nx := 0
	plen := pattern.len
	nlen := name.len
	for px < plen || nx < nlen {
		if px < plen {
			c := pattern[px]
			match c {
				`?` {
					// single-character wildcard
					if nx < nlen {
						px++
						nx++
						continue
					}
				}
				`*` {
					// zero-or-more-character wildcard
					// Try to match at nx.
					// If that doesn't work out, restart at nx+1 next.
					next_px = px
					next_nx = nx + 1
					px++
					continue
				}
				`[` {
					if nx < nlen {
						wanted_c := name[nx]
						mut is_inverted := false
						mut inner_match := false
						mut inner_idx := px + 1
						if inner_idx < plen && pattern[inner_idx] == `^` {
							is_inverted = true
							inner_idx++
						}
						for ; inner_idx < plen && pattern[inner_idx] != `]`; inner_idx++ {
							if pattern[inner_idx] == wanted_c {
								inner_match = true
							}
						}
						if inner_idx < plen && ((inner_match && !is_inverted)
							|| (!inner_match && is_inverted)) {
							px = inner_idx + 1
							nx++
							continue
						}
					}
				}
				else {
					// an ordinary character
					if nx < nlen && name[nx] == c {
						px++
						nx++
						continue
					}
				}
			}
		}
		if 0 < next_nx && next_nx <= nlen {
			// A mismatch, try restarting:
			px = next_px
			nx = next_nx
			continue
		}
		return false
	}
	// Matched all of `pattern` to all of `name`
	return true
}

// is_ascii returns true if all characters belong to the US-ASCII set ([` `..`~`])
@[direct_array_access; inline]
pub fn (s string) is_ascii() bool {
	$if @BACKEND == 'c' {
		// The word loop needs an optimizing C compiler to pay off; tcc's
		// per-byte code is slow enough that it wins there too.
		$if prod || tinyc {
			hi := u64(0x8080808080808080)
			mut i := 0
			for ; i + 8 <= s.len; i += 8 {
				mut w := u64(0)
				unsafe { vmemcpy(&w, s.str + i, 8) }
				if w & hi != 0 {
					return false
				}
				// For ASCII bytes no addition carries: 0x80 marks bytes >= ' '
				// and bytes > '~' respectively.
				from_space := (w + 0x6060606060606060) & hi
				after_tilde := (w + 0x0101010101010101) & hi
				if (from_space & ~after_tilde) != hi {
					return false
				}
			}
			for ; i < s.len; i++ {
				if s[i] < u8(` `) || s[i] > u8(`~`) {
					return false
				}
			}
			return true
		}
	}
	for i := 0; i < s.len; i++ {
		if s[i] < u8(` `) || s[i] > u8(`~`) {
			return false
		}
	}
	return true
}

// is_identifier checks if a string is a valid identifier (starts with letter/underscore, followed by letters, digits, or underscores)
@[direct_array_access]
pub fn (s string) is_identifier() bool {
	if s.len == 0 {
		return false
	}
	if !(s[0].is_letter() || s[0] == `_`) {
		return false
	}
	for i := 1; i < s.len; i++ {
		c := s[i]
		if !(c.is_letter() || c.is_digit() || c == `_`) {
			return false
		}
	}
	return true
}

// camel_to_snake convert string from camelCase to snake_case
// Example: assert 'Abcd'.camel_to_snake() == 'abcd'
// Example: assert 'aaBB'.camel_to_snake() == 'aa_bb'
// Example: assert 'BBaa'.camel_to_snake() == 'bb_aa'
// Example: assert 'HTTPServer'.camel_to_snake() == 'http_server'
// Example: assert 'HTTP2Server'.camel_to_snake() == 'http2_server'
// Example: assert 'XML2JSON'.camel_to_snake() == 'xml_2_json'
@[direct_array_access]
pub fn (s string) camel_to_snake() string {
	if s.len == 0 {
		return ''
	}
	if s.len == 1 {
		return s.to_lower_ascii()
	}
	mut b := unsafe { malloc_string_buffer(2 * s.len + 1) }
	// Rather than checking whether the iterator variable is > 1 inside the loop,
	// handle the first two chars separately to reduce load.
	mut pos := 2
	mut prev_is_upper := false
	mut prev_inserted_boundary := false
	unsafe {
		if s[0].is_capital() {
			b[0] = s[0] + 32
			b[1] = if s[1].is_capital() {
				prev_is_upper = true
				s[1] + 32
			} else {
				s[1]
			}
		} else {
			b[0] = s[0]
			if s[1].is_capital() {
				prev_is_upper = true
				if s[0] != `_` && s.len > 2 && !s[2].is_capital() {
					b[1] = `_`
					b[2] = s[1] + 32
					pos = 3
				} else {
					b[1] = s[1] + 32
				}
			} else {
				b[1] = s[1]
			}
		}
	}
	for i := 2; i < s.len; i++ {
		mut has_boundary_before_upper := false
		c := s[i]
		c_is_upper := c.is_capital()
		c_is_number := c.is_digit()
		next_is_lower := i + 1 < s.len && s[i + 1].is_letter() && !s[i + 1].is_capital()
		next2_is_lower := i + 2 < s.len && s[i + 2].is_letter() && !s[i + 2].is_capital()
		// Cases: `XML2JSON == xml_2_json` || `HTTP2Server == http2_server`
		skip_digit := c_is_number && prev_is_upper && !next_is_lower && next2_is_lower
		// Cases: `HTTPServer == http_server` || `getHTTPSUrl == get_https_url`
		if c_is_upper && prev_is_upper && i >= 2 && s[i - 2].is_capital() && next_is_lower
			&& c != `_` {
			unsafe {
				if b[pos - 1] != `_` {
					b[pos] = `_`
					pos++
				}
			}
			has_boundary_before_upper = true
		}
		// Cases: `aBcd == a_bcd` || `ABcd == ab_cd`
		// TODO: remove this workaround for v2's parser
		// vfmt off
		if ((c_is_upper && !prev_is_upper) ||
			(!c_is_upper && prev_is_upper && s[i - 2].is_capital() && !prev_inserted_boundary && !skip_digit))
			&& c != `_` {
			unsafe {
				if b[pos - 1] != `_` {
					b[pos] = `_`
					pos++
				}
			}
		}
		// vfmt on
		lower_c := if c_is_upper { c + 32 } else { c }
		unsafe {
			b[pos] = lower_c
		}
		prev_is_upper = c_is_upper
		prev_inserted_boundary = has_boundary_before_upper
		pos++
	}
	unsafe {
		b[pos] = 0
	}
	return unsafe { tos(b, pos) }
}

// snake_to_camel convert string from snake_case to camelCase
// Example: assert 'abcd'.snake_to_camel() == 'Abcd'
// Example: assert 'ab_cd'.snake_to_camel() == 'AbCd'
// Example: assert '_abcd'.snake_to_camel() == 'Abcd'
// Example: assert '_abcd_'.snake_to_camel() == 'Abcd'
@[direct_array_access]
pub fn (s string) snake_to_camel() string {
	if s.len == 0 {
		return ''
	}
	if s.len == 1 {
		return s.clone()
	}
	mut need_upper := true
	mut upper_c := `_`
	mut b := unsafe { malloc_string_buffer(s.len + 1) }
	mut i := 0
	for c in s {
		upper_c = if c >= `a` && c <= `z` { c - 32 } else { c }
		if c == `_` {
			need_upper = true
		} else if need_upper {
			unsafe {
				b[i] = upper_c
			}
			i++
			need_upper = false
		} else {
			unsafe {
				b[i] = c
			}
			i++
		}
	}
	unsafe {
		b[i] = 0
	}
	return unsafe { tos(b, i) }
}

@[params]
pub struct WrapConfig {
pub:
	width int    = 80
	end   string = '\n'
}

// wrap wraps the string `s` when each line exceeds the width specified in `width` .
// (default value is 80), and will use `end` (default value is '\n') as a line break.
// Example: assert 'Hello, my name is Carl and I am a delivery'.wrap(width: 20) == 'Hello, my name is\nCarl and I am a\ndelivery'
pub fn (s string) wrap(config WrapConfig) string {
	if config.width <= 0 {
		return ''
	}
	words := s.fields()
	if words.len == 0 {
		return ''
	}
	mut sb := strings.new_builder(s.len)
	sb.write_string(words[0])
	mut space_left := config.width - words[0].len_utf8()
	for i in 1 .. words.len {
		word := words[i]
		word_len := word.len_utf8()
		if word_len + 1 > space_left {
			sb.write_string(config.end)
			sb.write_string(word)
			space_left = config.width - word_len
		} else {
			sb.write_string(' ')
			sb.write_string(word)
			space_left -= 1 + word_len
		}
	}
	return sb.str()
}

// hex returns a string with the hexadecimal representation of the bytes of the string `s` .
pub fn (s string) hex() string {
	if s == '' {
		return ''
	}
	return unsafe { data_to_hex_string(s.str, s.len) }
}

@[unsafe]
fn data_to_hex_string(data &u8, len int) string {
	mut hex := malloc_string_buffer(u64(len) * 2 + 1)
	mut dst := 0
	for c in 0 .. len {
		b := data[c]
		n0 := b >> 4
		n1 := b & 0xF
		hex[dst] = if n0 < 10 { n0 + `0` } else { n0 + `W` }
		hex[dst + 1] = if n1 < 10 { n1 + `0` } else { n1 + `W` }
		dst += 2
	}
	hex[dst] = 0
	return tos(hex, dst)
}

pub struct RunesIterator {
mut:
	s string
	i int
}

// runes_iterator creates an iterator over all the runes in the given string `s`.
// It can be used in `for r in s.runes_iterator() {`, as a direct substitute to
// calling .runes(): `for r in s.runes() {`, which needs an intermediate allocation
// of an array.
pub fn (s string) runes_iterator() RunesIterator {
	return RunesIterator{
		s: s
		i: 0
	}
}

// next is the method that will be called for each iteration in `for r in s.runes_iterator() {` .
pub fn (mut ri RunesIterator) next() ?rune {
	if ri.i >= ri.s.len {
		return none
	}
	r, char_len := utf8_decode_rune(unsafe { &ri.s.str[ri.i] }, ri.s.len - ri.i)
	ri.i += if char_len > 0 { char_len } else { 1 }
	return r
}

// rpad pads right side of the string using the value * times supplied
@[inline]
pub fn (s string) rpad(value string, times int) string {
	if times <= 0 { return s.clone() }
	return s + value.repeat(times)
}

// lpad pads left side of the string using the value * times supplied
@[inline]
pub fn (s string) lpad(value string, times int) string {
	if times <= 0 { return s.clone() }
	return value.repeat(times) + s
}

// rfill fills the right side of the string with the rune till max_len
@[inline]
pub fn (s string) rfill(value rune, max_len int) string {
	if max_len <= 0 { return s.clone() }
	len := s.runes().len
	if len >= max_len { return s.clone() }
	return s + value.str().repeat(max_len - len)
}

// lfill fills the left side of the string with the rune till max_len
@[inline]
pub fn (s string) lfill(value rune, max_len int) string {
	if max_len <= 0 { return s.clone() }
	len := s.runes().len
	if len >= max_len { return s.clone() }
	return value.str().repeat(max_len - len) + s
}
