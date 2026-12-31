/*
regex 1.0 alpha

Copyright (c) 2019-2024 Dario Deledda. All rights reserved.
Use of this source code is governed by an MIT license
that can be found in the LICENSE file.
*/
module regex

import strings

/******************************************************************************
*
* Inits
*
******************************************************************************/
// regex_base returns a regex object (`RE`) generated from `pattern` string and
// detailed information in re_err, err_pos, if an error occurred.
pub fn regex_base(pattern string) (RE, int, int) {
	// init regex
	mut re := RE{}
	re.prog = []Token{len: pattern.len + 1} // max program length, can not be longer then the pattern
	re.cc = []CharClass{len: pattern.len} // can not be more char class the length of the pattern
	re.group_csave_flag = false // enable continuos group saving
	re.group_max_nested = pattern.len >> 1 // set max 128 group nested
	re.group_max = pattern.len >> 1 // we can't have more groups than the half of the pattern legth

	re.group_stack = []int{len: re.group_max, init: -1}
	re.group_data = []int{len: re.group_max, init: -1}

	re_err, err_pos := re.impl_compile(pattern)
	return re, re_err, err_pos
}

/******************************************************************************
*
* Utilities
*
******************************************************************************/
// get_group_bounds_by_name returns the named group's bounds or (-1, -1) if unavailable.
pub fn (re &RE) get_group_bounds_by_name(group_name string) (int, int) {
	if id := re.group_map[group_name] {
		return re.get_group_bounds_by_id(id - 1)
	}
	return -1, -1
}

// get_group_by_name returns the named group's text or an empty string if unavailable.
pub fn (re &RE) get_group_by_name(in_txt string, group_name string) string {
	if id := re.group_map[group_name] {
		return re.get_group_by_id(in_txt, id - 1)
	}
	return ''
}

// get_group_by_id returns the group's text or an empty string if unavailable.
pub fn (re &RE) get_group_by_id(in_txt string, group_id int) string {
	start, end := re.get_group_bounds_by_id(group_id)
	if start >= 0 && end > start {
		return in_txt[start..end]
	}
	return ''
}

// get_group_bounds_by_id returns the group's bounds or (-1, -1) if unavailable.
pub fn (re &RE) get_group_bounds_by_id(group_id int) (int, int) {
	if group_id >= 0 && group_id < re.group_count && group_id < re.groups.len / 2 {
		index := group_id * 2
		return re.groups[index], re.groups[index + 1]
	}
	return -1, -1
}

pub struct Re_group {
pub:
	start int = -1
	end   int = -1
}

// get_group_list return a list of Re_group for the found groups
pub fn (re &RE) get_group_list() []Re_group {
	mut res := []Re_group{len: re.groups.len >> 1}
	mut gi := 0
	// println("len: ${re.groups.len} groups: ${re.groups}")

	for gi < re.groups.len {
		if re.groups[gi] >= 0 {
			txt_st := re.groups[gi]
			txt_en := re.groups[gi + 1]

			// println("#${gi/2} start: ${re.groups[gi]} end: ${re.groups[gi + 1]} ")
			if txt_st >= 0 && txt_en >= txt_st {
				tmp := Re_group{
					start: re.groups[gi]
					end:   re.groups[gi + 1]
				}
				// println(tmp)
				res[gi >> 1] = tmp
			} else {
				res[gi >> 1] = Re_group{}
			}
		}
		gi += 2
	}
	return res
}

/******************************************************************************
*
* Matchers
*
******************************************************************************/
// literal_fastpath_ok reports whether the compiled program can be matched with
// direct byte searches instead of the bytecode VM. Debug logging and flags that
// alter byte matching still use the VM.
@[inline]
fn (re &RE) literal_fastpath_ok() bool {
	return re.literal_only && re.debug == 0 && re.literal.len > 0
		&& (re.flag & literal_flags_mask) == 0
}

// match_string Match the pattern with the in_txt string
@[direct_array_access]
pub fn (re &RE) match_string(in_txt string) (int, int) {
	if re.literal_fastpath_ok() {
		if in_txt.starts_with(re.literal) {
			end := re.literal.len
			ok, _ := re.check_anchors(in_txt, 0, end)
			if ok {
				return 0, end
			}
			return no_match_found, 0
		}
		// The VM reports how many bytes matched before the first mismatch as
		// the end offset on failure, so keep that result identical here.
		limit := if in_txt.len < re.literal.len { in_txt.len } else { re.literal.len }
		mut k := 0
		for k < limit && in_txt[k] == re.literal[k] {
			k++
		}
		return no_match_found, k
	}
	unsafe {
		start, mut end := re.match_base(in_txt.str, in_txt.len)
		if end > in_txt.len {
			end = in_txt.len
		}

		if start >= 0 && end >= start {
			ok, _ := re.check_anchors(in_txt, start, end)
			if ok {
				return start, end
			}
			return no_match_found, 0
		}
		return start, end
	}
}

// matches_string Checks if the pattern matches the in_txt string
pub fn (re &RE) matches_string(in_txt string) bool {
	if re.literal_fastpath_ok() {
		if !in_txt.starts_with(re.literal) {
			return false
		}
		ok, _ := re.check_anchors(in_txt, 0, re.literal.len)
		return ok
	}
	start, _ := re.match_string(in_txt)
	return start != no_match_found
}

/******************************************************************************
*
* Finders
*
******************************************************************************/
@[direct_array_access; inline]
fn (re &RE) check_anchors(in_txt string, start int, end int) (bool, bool) {
	flags := re.flag | re.pattern_anchors
	// `^` means start of the source string.
	if (flags & f_ms) != 0 && start > 0 {
		return false, true
	}
	// `$` means end of the source string, or right before a newline.
	if (flags & f_me) != 0 && end < in_txt.len {
		if in_txt[end] in new_line_list {
			return true, false
		}
		// When `^` is also present, scanning forward can never recover.
		return false, (flags & f_ms) != 0
	}
	return true, false
}

// find_literal searches a literal-only program starting at byte offset `from`,
// checking the same anchors as the bytecode find loop.
fn (mut re RE) find_literal(in_txt string, from int) (int, int) {
	re.reset()
	mut pos := in_txt.index_after_(re.literal, from)
	for pos >= 0 {
		end := pos + re.literal.len
		ok, stop_scan := re.check_anchors(in_txt, pos, end)
		if ok {
			return pos, end
		}
		if stop_scan {
			break
		}
		pos = in_txt.index_after_(re.literal, pos + 1)
	}
	return -1, -1
}

// scan_from tries to match in_txt starting at byte offset i, validating anchors
// against the whole string. It returns the absolute match bounds, whether a
// valid match was found, and whether scanning should stop early.
@[direct_array_access; inline]
fn (mut re RE) scan_from(in_txt string, i int) (int, int, bool, bool) {
	unsafe {
		s, e := re.match_base(in_txt.str + i, in_txt.len - i)
		if s < 0 || e < s {
			return -1, -1, false, false
		}
		abs_start := i + s
		abs_end := if e > in_txt.len - i { in_txt.len } else { i + e }
		ok, stop_scan := re.check_anchors(in_txt, abs_start, abs_end)
		if !ok {
			return -1, -1, false, stop_scan
		}
		return abs_start, abs_end, true, false
	}
}

// scan_boundary skips UTF-8 continuation bytes, including when the caller
// supplied an offset in the middle of a character.
@[inline]
fn (re &RE) scan_boundary(text string, start int) int {
	mut i := start
	if (re.flag & f_bin) == 0 {
		for i < text.len && (text[i] & 0xc0) == 0x80 {
			i++
		}
	}
	return i
}

// find returns the first match's byte offsets in the input string.
pub fn (mut re RE) find(in_txt string) (int, int) {
	return re.find_from(in_txt, 0)
}

// find_from returns the first match at or after the given byte offset.
pub fn (mut re RE) find_from(in_txt string, start int) (int, int) {
	if start < 0 || start > in_txt.len {
		return -1, -1
	}
	if re.literal_fastpath_ok() {
		return re.find_literal(in_txt, start)
	}
	mut i := re.scan_boundary(in_txt, start)
	for i <= in_txt.len {
		abs_start, abs_end, ok, stop_scan := re.scan_from(in_txt, i)
		if ok {
			if i > 0 {
				re.offset_captures(i)
			}
			return abs_start, abs_end
		}
		if stop_scan {
			break
		}
		i = re.scan_boundary(in_txt, i + 1)
	}
	return -1, -1
}

// offset_captures translates the match attempt's offsets to source byte positions.
fn (mut re RE) offset_captures(offset int) {
	for i in 0 .. re.groups.len {
		if re.groups[i] >= 0 {
			re.groups[i] += offset
		}
	}
	if re.group_csave_flag {
		// Each record after the count is [group id, start, end].
		for i := 2; i + 1 < re.group_csave.len; i += 3 {
			if re.group_csave[i] >= 0 {
				re.group_csave[i] += offset
			}
			if re.group_csave[i + 1] >= 0 {
				re.group_csave[i + 1] += offset
			}
		}
	}
}

// find_all returns byte offsets for all non-overlapping matches.
//
// Usage:
// ```v
// blurb := 'foobar boo steelbar toolbox foot tooooot'
// mut re := regex.regex_opt('f|t[eo]+')?
// res := re.find_all(blurb) // [0, 3, 12, 15, 20, 23, 28, 31, 33, 39]
// ```
@[direct_array_access]
pub fn (mut re RE) find_all(in_txt string) []int {
	mut i := 0
	mut res := []int{}

	for i <= in_txt.len {
		abs_start, abs_end, ok, stop_scan := re.scan_from(in_txt, i)
		if ok {
			res << abs_start
			res << abs_end
			if abs_end > abs_start {
				i = abs_end
			} else {
				i = re.scan_boundary(in_txt, abs_end + 1)
			}
			continue
		}
		if stop_scan {
			break
		}
		i = re.scan_boundary(in_txt, i + 1)
	}
	return res
}

// split returns the sections of string around the regex
//
// Usage:
// ```v
// blurb := 'foobar boo steelbar toolbox foot tooooot'
// mut re := regex.regex_opt('f|t[eo]+')?
// res := re.split(blurb) // ['bar boo s', 'lbar ', 'lbox ', 't ', 't']
// ```
pub fn (mut re RE) split(in_txt string) []string {
	pos := re.find_all(in_txt)

	mut sections := []string{cap: pos.len / 2 + 1}

	if pos.len == 0 {
		return [in_txt]
	}
	mut last_end := 0
	for i := 0; i < pos.len; i += 2 {
		start, end := pos[i], pos[i + 1]
		// A zero-width separator at either boundary does not create a section.
		if start == end && (start == 0 || start == in_txt.len) {
			continue
		}
		sections << in_txt[last_end..start]
		last_end = end
	}
	sections << in_txt[last_end..]
	return sections
}

// find_all_str returns all non-overlapping matches as strings.
@[direct_array_access]
pub fn (mut re RE) find_all_str(in_txt string) []string {
	mut i := 0
	mut res := []string{}

	for i <= in_txt.len {
		abs_start, abs_end, ok, stop_scan := re.scan_from(in_txt, i)
		if ok {
			res << in_txt[abs_start..abs_end]
			if abs_end > abs_start {
				i = abs_end
			} else {
				i = re.scan_boundary(in_txt, abs_end + 1)
			}
			continue
		}
		if stop_scan {
			break
		}
		i = re.scan_boundary(in_txt, i + 1)
	}
	return res
}

/******************************************************************************
*
* Replacers
*
******************************************************************************/
// replace_simple return a string where the matches are replaced with the replace string
pub fn (mut re RE) replace_simple(in_txt string, repl string) string {
	pos := re.find_all(in_txt)

	if pos.len > 0 {
		mut res := ''
		mut i := 0

		mut s1 := 0
		mut e1 := in_txt.len

		for i < pos.len {
			e1 = pos[i]
			res += in_txt[s1..e1] + repl
			s1 = pos[i + 1]
			i += 2
		}

		res += in_txt[s1..]
		return res
	}
	return in_txt
}

// type of function used for custom replace
// in_txt  source text
// start   index of the start of the match in in_txt
// end     index of the end   of the match in in_txt
// the match is in in_txt[start..end]
pub type FnReplace = fn (re RE, in_txt string, start int, end int) string

// replace_by_fn calls repl_fn for every match, including empty matches.
pub fn (mut re RE) replace_by_fn(in_txt string, repl_fn FnReplace) string {
	return re.replace_matches(in_txt, '', repl_fn)
}

fn (mut re RE) replace_matches(in_txt string, repl_str string, repl_fn ?FnReplace) string {
	mut res := strings.new_builder(in_txt.len)
	mut last_end := 0
	mut i := 0
	for i <= in_txt.len {
		s, e := re.find_from(in_txt, i)
		if s < 0 {
			break
		}
		res.write_string(in_txt[last_end..s])
		if callback := repl_fn {
			res.write_string(callback(re, in_txt, s, e))
		} else {
			res.write_string(re.parsed_replace_string(in_txt, repl_str))
		}
		last_end = e
		// Advance the scan only. The next unmatched slice keeps the character.
		i = if e == s { e + 1 } else { e }
	}
	res.write_string(in_txt[last_end..])
	return res.str()
}

fn (re &RE) parsed_replace_string(in_txt string, repl string) string {
	str_lst := repl.split('\\')
	mut res := str_lst[0]
	mut i := 1
	for i < str_lst.len {
		tmp := str_lst[i]
		// println("tmp: ${tmp}")
		if tmp.len > 0 && tmp[0] >= `0` && tmp[0] <= `9` {
			group_id := int(tmp[0] - `0`)
			group := re.get_group_by_id(in_txt, group_id)
			// println("group: ${group_id} [${group}]")
			res += '${group}${tmp[1..]}'
		} else {
			res += '\\' + tmp
		}
		i++
	}
	return res
}

// replace substitutes repl_str for every match, including empty matches.
// The replacement can refer to captured groups.
pub fn (re &RE) replace(in_txt string, repl_str string) string {
	// Matching updates counters, captures, and backtracking state. Keep those changes local so
	// replace can also be used with shared or constant compiled regular expressions.
	mut worker := *re
	worker.prog = re.prog.clone()
	worker.groups = re.groups.clone()
	worker.state_list = re.state_list.clone()
	worker.group_csave = re.group_csave.clone()
	worker.group_stack = re.group_stack.clone()
	worker.group_data = re.group_data.clone()
	return worker.replace_matches(in_txt, repl_str, none)
}

// replace_n return a string where the first count matches are replaced with the repl_str string,
// if count is > 0 the replace began from the start of the string toward the end
// if count is < 0 the replace began from the end of the string toward the start
// if count is 0 do nothing
pub fn (mut re RE) replace_n(in_txt string, repl_str string, count int) string {
	mut i := 0
	mut index := 0
	mut i_p := 0
	mut res := strings.new_builder(in_txt.len)
	mut lst := re.find_all(in_txt)

	if count < 0 { // start from the right of the string
		lst = unsafe { lst#[count * 2..] } // limitate the number of substitions
	} else if count > 0 { // start from the left of the string
		lst = unsafe { lst#[..count * 2] } // limitate the number of substitions
	} else if count == 0 { // no replace
		return in_txt
	}

	// println("found: ${lst}")
	for index < lst.len {
		i = lst[index]
		res.write_string(in_txt[i_p..i])
		res.write_string(repl_str)
		index++
		i_p = lst[index]
		index++
	}
	i = i_p
	res.write_string(in_txt[i..])

	return res.str()
}
