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
// get_group_bounds_by_name get a group boundaries by its name
pub fn (re &RE) get_group_bounds_by_name(group_name string) (int, int) {
	if group_name in re.group_map {
		tmp_index := re.group_map[group_name] - 1
		start := re.groups[tmp_index * 2]
		end := re.groups[tmp_index * 2 + 1]
		return start, end
	}
	return -1, -1
}

// get_group_by_name get a group boundaries by its name
pub fn (re &RE) get_group_by_name(in_txt string, group_name string) string {
	if group_name in re.group_map {
		tmp_index := re.group_map[group_name] - 1
		start := re.groups[tmp_index * 2]
		end := re.groups[tmp_index * 2 + 1]
		if start >= 0 && end > start {
			return in_txt[start..end]
		}
	}
	return ''
}

// get_group_by_id get a group string by its id
pub fn (re &RE) get_group_by_id(in_txt string, group_id int) string {
	if group_id < (re.groups.len >> 1) {
		index := group_id * 2
		start := re.groups[index]
		end := re.groups[index + 1]
		if start >= 0 && end > start {
			return in_txt[start..end]
		}
	}
	return ''
}

// get_group_by_id get a group boundaries by its id
pub fn (re &RE) get_group_bounds_by_id(group_id int) (int, int) {
	if group_id < re.group_count {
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
	// `^` means start of the source string.
	if (re.flag & f_ms) != 0 && start > 0 {
		return false, true
	}
	// `$` means end of the source string, or right before a newline.
	if (re.flag & f_me) != 0 && end < in_txt.len {
		if in_txt[end] in new_line_list {
			return true, false
		}
		// When `^` is also present, scanning forward can never recover.
		return false, (re.flag & f_ms) != 0
	}
	return true, false
}

/*
// find internal implementation HERE for reference do not remove!!
@[direct_array_access]
fn (mut re RE) find_imp(in_txt string) (int,int) {
	old_flag := re.flag
	re.flag |= f_src  // enable search mode

	start, mut end := re.match_base(in_txt.str, in_txt.len)
	//print("Find [${start},${end}] '${in_txt[start..end]}'")
	if end > in_txt.len {
		end = in_txt.len
	}
	re.flag = old_flag

	if start >= 0 && end > start {
		return start, end
	}
	return no_match_found, 0
}
*/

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

// find try to find the first match in the input string
@[direct_array_access]
pub fn (mut re RE) find(in_txt string) (int, int) {
	if re.literal_fastpath_ok() {
		return re.find_literal(in_txt, 0)
	}
	// old_flag := re.flag
	// re.flag |= f_src  // enable search mode

	mut i := 0
	for i <= in_txt.len {
		mut s := -1
		mut e := -1
		unsafe {
			// tmp_str := tos(in_txt.str + i, in_txt.len - i)
			// println("Check: [${tmp_str}]")
			s, e = re.match_base(in_txt.str + i, in_txt.len - i)

			if s >= 0 && e >= s {
				abs_start := i + s
				abs_end := i + e
				ok, stop_scan := re.check_anchors(in_txt, abs_start, abs_end)
				if !ok {
					if stop_scan {
						break
					}
					i++
					continue
				}
				// println("find match in: ${i+s},${i+e} [${in_txt[i+s..i+e]}]")
				// re.flag = old_flag
				mut gi := 0
				for gi < re.groups.len {
					if re.groups[gi] >= 0 {
						re.groups[gi] += i
					}
					gi++
				}
				return abs_start, abs_end
			}
			i++
		}
	}
	// re.flag = old_flag
	return -1, -1
}

// find try to find the first match in the input string strarting from start index
@[direct_array_access]
pub fn (mut re RE) find_from(in_txt string, start int) (int, int) {
	if start < 0 {
		return -1, -1
	}
	if re.literal_fastpath_ok() {
		return re.find_literal(in_txt, start)
	}
	old_flag := re.flag
	// re.flag |= f_src // enable search mode

	mut i := start
	if i < 0 {
		return -1, -1
	}
	for i <= in_txt.len {
		//--- speed references ---

		mut s := -1
		mut e := -1

		unsafe {
			tmp_str := tos(in_txt.str + i, in_txt.len - i)
			s, e = re.match_string(tmp_str)
		}
		//------------------------
		// s,e = re.find_imp(in_txt[i..])
		//------------------------
		if s >= 0 && e >= s {
			abs_start := i + s
			abs_end := i + e
			ok, stop_scan := re.check_anchors(in_txt, abs_start, abs_end)
			if !ok {
				if stop_scan {
					break
				}
				i++
				continue
			}
			// println("find match in: ${i+s},${i+e} [${in_txt[i+s..i+e]}]")
			re.flag = old_flag
			mut gi := 0
			for gi < re.groups.len {
				if re.groups[gi] >= 0 {
					re.groups[gi] += i
				}
				gi++
			}
			return abs_start, abs_end
		} else {
			i++
		}
	}
	re.flag = old_flag
	return -1, -1
}

// find_all find all the non overlapping occurrences of the match pattern and return the start and end index of the match
//
// Usage:
// ```v
// blurb := 'foobar boo steelbar toolbox foot tooooot'
// mut re := regex.regex_opt('f|t[eo]+')?
// res := re.find_all(blurb) // [0, 3, 12, 15, 20, 23, 28, 31, 33, 39]
// ```
@[direct_array_access]
pub fn (mut re RE) find_all(in_txt string) []int {
	// old_flag := re.flag
	// re.flag |= f_src // enable search mode

	mut i := 0
	mut res := []int{}

	for i <= in_txt.len {
		mut s := -1
		mut e := -1
		unsafe {
			// tmp_str := in_txt[i..]
			// tmp_str := tos(in_txt.str + i, in_txt.len - i)
			// println("Check: [${tmp_str}]")
			s, e = re.match_base(in_txt.str + i, in_txt.len - i)

			if s >= 0 && e >= s {
				abs_start := i + s
				abs_end := i + e
				ok, stop_scan := re.check_anchors(in_txt, abs_start, abs_end)
				if !ok {
					if stop_scan {
						break
					}
					i++
					continue
				}
				res << abs_start
				res << abs_end
				if e > s {
					i += e
				} else {
					i++
				}
				continue
			}
			/*
			if e > 0 {
				i += e
				continue
			}
			*/
			i++
		}
	}
	// re.flag = old_flag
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

// find_all_str find all the non overlapping occurrences of the match pattern, return a string list
@[direct_array_access]
pub fn (mut re RE) find_all_str(in_txt string) []string {
	// old_flag := re.flag
	// re.flag |= f_src // enable search mode

	mut i := 0
	mut res := []string{}

	for i <= in_txt.len {
		mut s := -1
		mut e := -1
		unsafe {
			// tmp_str := in_txt[i..]
			// tmp_str := tos(in_txt.str + i, in_txt.len - i)
			// println("Check: [${tmp_str}]")
			s, e = re.match_base(in_txt.str + i, in_txt.len - i)

			if s >= 0 && e >= s {
				abs_start := i + s
				abs_end := i + e
				ok, stop_scan := re.check_anchors(in_txt, abs_start, abs_end)
				if !ok {
					if stop_scan {
						break
					}
					i++
					continue
				}
				tmp_str := tos(in_txt.str + i, in_txt.len - i)
				mut tmp_e := if e > tmp_str.len { tmp_str.len } else { e }
				// println("Found: ${s}:${e} [${tmp_str[s..e]}]")
				res << tmp_str[s..tmp_e]
				if e > s {
					i += e
				} else {
					i++
				}
				continue
			}
		}
		/*
		if e > 0 {
			i += e
			continue
		}
		*/
		i++
	}
	// re.flag = old_flag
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

// replace_by_fn return a string where the matches are replaced with the string from the repl_fn callback function
pub fn (mut re RE) replace_by_fn(in_txt string, repl_fn FnReplace) string {
	mut i := 0
	mut res := strings.new_builder(in_txt.len)
	mut last_end := 0

	for i < in_txt.len {
		// println("Find Start. ${i} [${in_txt[i..]}]")
		s, e := re.find_from(in_txt, i)
		// println("Find End.")
		if s >= 0 && e > s {
			// println("find match in: ${s},${e} [${in_txt[s..e]}]")

			if last_end < s {
				res.write_string(in_txt[last_end..s])
			}
			/*
			for g_i in 0 .. re.group_count {
				re.groups[g_i * 2] += i
				re.groups[(g_i * 2) + 1] += i
			}
			*/
			repl := repl_fn(re, in_txt, s, e)
			// println("repl res: ${repl}")
			res.write_string(repl)
			// res.write_string("[[${in_txt[s..e]}]]")

			last_end = e
			i = e
		} else {
			break
			// i++
		}
		// println(i)
	}
	if last_end >= 0 && last_end < in_txt.len {
		res.write_string(in_txt[last_end..])
	}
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

// replace return a string where the matches are replaced with the repl_str string,
// this function supports groups in the replace string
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

	mut i := 0
	mut res := strings.new_builder(in_txt.len)
	mut last_end := 0

	for i < in_txt.len {
		// println("Find Start. ${i} [${in_txt[i..]}]")
		s, e := worker.find_from(in_txt, i)
		// println("Find End.")
		if s >= 0 && e > s {
			// println("find match in: ${s},${e} [${in_txt[s..e]}]")

			if last_end < s {
				res.write_string(in_txt[last_end..s])
			}
			/*
			for g_i in 0 .. re.group_count {
				re.groups[g_i * 2] += i
				re.groups[(g_i * 2) + 1] += i
			}
			*/
			// repl := repl_fn(re, in_txt, s, e)
			repl := worker.parsed_replace_string(in_txt, repl_str)
			// println("repl res: ${repl}")
			res.write_string(repl)
			// res.write_string("[[${in_txt[s..e]}]]")

			last_end = e
			i = e
		} else {
			break
			// i++
		}
		// println(i)
	}
	if last_end >= 0 && last_end < in_txt.len {
		res.write_string(in_txt[last_end..])
	}
	return res.str()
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
