module regex

import strings

// literal_only programs are compiled from a pure sequence of exact ASCII
// characters. These tests compare the direct byte-search path against the same
// compiled program with the fast path disabled, so any divergence in
// (start, end) results, matches, or find offsets is caught.
struct LiteralCase {
	pattern      string
	texts        []string
	want_literal bool
	want_bytes   string
}

fn compile_literal_re(pattern string) RE {
	return regex_opt(pattern) or { panic('compile "${pattern}": ${err}') }
}

fn check_literal_case(c LiteralCase) {
	mut fast := compile_literal_re(c.pattern)
	assert fast.literal_only == c.want_literal, 'pattern "${c.pattern}": literal_only=${fast.literal_only}'
	assert fast.literal == c.want_bytes, 'pattern "${c.pattern}": literal="${fast.literal}"'

	mut vm := fast
	vm.literal_only = false
	vm.prog = fast.prog.clone()

	for text in c.texts {
		fs, fe := fast.match_string(text)
		vs, ve := vm.match_string(text)
		assert fs == vs && fe == ve, 'match_string "${c.pattern}" on "${text}": fast (${fs},${fe}) vs vm (${vs},${ve})'
		assert fast.matches_string(text) == vm.matches_string(text), 'matches_string "${c.pattern}" on "${text}"'

		ffs, ffe := fast.find(text)
		vfs, vfe := vm.find(text)
		assert ffs == vfs && ffe == vfe, 'find "${c.pattern}" on "${text}": fast (${ffs},${ffe}) vs vm (${vfs},${vfe})'
		assert fast.groups == vm.groups, 'find groups "${c.pattern}" on "${text}"'

		for start in [-2, -1, 0, 1, 2, 3, text.len, text.len + 1] {
			a, b := fast.find_from(text, start)
			x, y := vm.find_from(text, start)
			assert a == x && b == y, 'find_from(${start}) "${c.pattern}" on "${text}": fast (${a},${b}) vs vm (${x},${y})'
		}
	}
}

fn test_literal_fastpath_parity() {
	cases := [
		LiteralCase{'abc', ['', 'a', 'ab', 'abc', 'abx', 'xabc', 'abcabc', 'abc\n', 'abc\r'], true, 'abc'},
		LiteralCase{'a', ['', 'a', 'b', 'aaa', '\xc3a', 'a\xc3\xa9'], true, 'a'},
		LiteralCase{'aaa', ['aa', 'aaa', 'aaaa', 'baaab'], true, 'aaa'},
		LiteralCase{'banana', ['ban', 'banana', 'xxbananaxy'], true, 'banana'},
		LiteralCase{r'\.a\*b\?\(c\)\[\]', ['.a*b?(c)[]', 'x.a*b?(c)[]y', '.a*b?(c)['], true, '.a*b?(c)[]'},
		LiteralCase{r'\x41\x42\x43', ['ABC', 'xABC', 'AB'], true, 'ABC'},
		LiteralCase{r'\X0041', ['A', 'xA'], true, 'A'},
		LiteralCase{'a^b', ['a^b', 'a$b', 'a^'], true, 'a^b'},
		LiteralCase{r'^abc', ['abc', 'xabc', 'abcx', '', 'abc\nabc'], true, 'abc'},
		LiteralCase{r'abc$', ['abc', 'xabc', 'abcx', 'abc\n', 'abcxabc', 'abc\nabc'], true, 'abc'},
		LiteralCase{r'^abc$', ['abc', 'abcd', 'abc\n', 'xabc', ''], true, 'abc'},
		LiteralCase{'', ['', 'a', 'abc'], false, ''},
		LiteralCase{'é', ['', 'é', 'xé', 'café'], false, ''},
		LiteralCase{'café', ['café', 'xcafé', 'cafe'], false, ''},
		LiteralCase{'日本語', ['日本語', 'x日本語y'], false, ''},
		// \x00 emits no program token, so the compiled program is just 'a'.
		LiteralCase{r'\x00a', ['\x00a', 'a', ''], true, 'a'},
		LiteralCase{r'a{3}', ['aaa', 'xaaay'], false, ''},
		LiteralCase{r'a+', ['a', 'aaa', ''], false, ''},
		LiteralCase{r'a*', ['', 'aaa'], false, ''},
		LiteralCase{r'a?', ['', 'a'], false, ''},
		LiteralCase{r'(abc)', ['abc', 'xabc'], false, ''},
		LiteralCase{r'[abc]', ['a', 'abc'], false, ''},
		LiteralCase{r'a.c', ['abc', 'a\nc'], false, ''},
		LiteralCase{r'a|b', ['a', 'b', 'ab'], false, ''},
	]
	for c in cases {
		check_literal_case(c)
	}
}

// Explicit results anchor the parity checks above to the documented semantics:
// match_string is anchored at offset 0, find scans forward, and $ is satisfied
// by the position right before a newline.
fn test_literal_fastpath_results() {
	mut exact := compile_literal_re('abc')
	start, end := exact.match_string('abc')
	assert start == 0 && end == 3
	miss_start, miss_end := exact.match_string('abx')
	assert miss_start == no_match_found && miss_end == 2
	found_start, found_end := exact.find('xxabcyy')
	assert found_start == 2 && found_end == 5
	from_start, from_end := exact.find_from('xxabcyy', 3)
	assert from_start == no_match_found && from_end == -1

	mut anchored := compile_literal_re(r'^abc$')
	ok_start, ok_end := anchored.match_string('abc\n')
	assert ok_start == 0 && ok_end == 3
	bad_start, _ := anchored.match_string('abcd')
	assert bad_start == no_match_found
	miss_found, _ := anchored.find('abcd')
	assert miss_found == -1
}

// Flags that alter how bytes are matched must keep using the bytecode VM even
// when the compiled program is a pure literal.
fn test_literal_fastpath_disabled_by_flags() {
	flags := [f_ci, f_nl, f_bin, f_efm, f_src]
	for flag in flags {
		mut fast := compile_literal_re('abc')
		fast.flag |= flag
		mut vm := fast
		vm.literal_only = false
		vm.prog = fast.prog.clone()

		for text in ['abc', 'ABC', 'xabc', 'ab\nc', 'ab'] {
			a, b := fast.match_string(text)
			x, y := vm.match_string(text)
			assert a == x && b == y, 'flag ${flag} match_string on "${text}"'
			assert fast.matches_string(text) == vm.matches_string(text), 'flag ${flag} matches_string'
			c, d := fast.find(text)
			u, v := vm.find(text)
			assert c == u && d == v, 'flag ${flag} find on "${text}"'
			e, f := fast.find_from(text, 1)
			s, t := vm.find_from(text, 1)
			assert e == s && f == t, 'flag ${flag} find_from on "${text}"'
		}
	}

	mut debug_re := compile_literal_re('abc')
	debug_re.debug = 1
	debug_re.log_func = silent_log
	mut debug_vm := debug_re
	debug_vm.literal_only = false
	debug_vm.prog = debug_re.prog.clone()
	a, b := debug_re.find('xabc')
	x, y := debug_vm.find('xabc')
	assert a == x && b == y
}

fn silent_log(_ string) {}

fn next_fuzz_u32(seed u64) u32 {
	next := seed * 6364136223846793005 + 1442695040888963407
	return u32(next >> 32)
}

// A deterministic differential check over short random patterns and inputs,
// including anchors, escaped metacharacters, and invalid UTF-8 bytes.
fn test_literal_fastpath_differential_random() {
	alphabet := [
		`a`,
		`b`,
		`c`,
		`.`,
		`^`,
		`$`,
		`*`,
		`+`,
		`?`,
		`[`,
		`]`,
		`(`,
		`)`,
		`\\`,
		`|`,
		`{`,
		`}`,
		`-`,
	]
	text_alphabet := [`a`, `b`, `c`, `.`, ` `, `\n`, `\r`, `x`, u8(0xc3), u8(0xa9)]
	mut seed := u64(0x5eed1234)
	mut checked_literals := 0
	for _ in 0 .. 300 {
		seed = seed * 6364136223846793005 + 1442695040888963407
		mut pat := strings.new_builder(8)
		pat_len := int(next_fuzz_u32(seed) % 7)
		for _ in 0 .. pat_len {
			seed = seed * 6364136223846793005 + 1442695040888963407
			pat.write_u8(alphabet[int(next_fuzz_u32(seed) % alphabet.len)])
		}
		pattern := pat.str()
		compiled, re_err, _ := regex_base(pattern)
		if re_err != compile_ok {
			continue
		}
		mut fast := compiled
		mut vm := fast
		vm.literal_only = false
		vm.prog = fast.prog.clone()
		if fast.literal_only {
			checked_literals++
		}
		for _ in 0 .. 12 {
			seed = seed * 6364136223846793005 + 1442695040888963407
			mut txt := strings.new_builder(12)
			txt_len := int(next_fuzz_u32(seed) % 11)
			for _ in 0 .. txt_len {
				seed = seed * 6364136223846793005 + 1442695040888963407
				txt.write_u8(text_alphabet[int(next_fuzz_u32(seed) % text_alphabet.len)])
			}
			text := txt.str()
			a, b := fast.match_string(text)
			x, y := vm.match_string(text)
			assert a == x && b == y, 'match_string "${pattern}" on "${text}": (${a},${b}) vs (${x},${y})'
			assert fast.matches_string(text) == vm.matches_string(text), 'matches_string "${pattern}"'
			c, d := fast.find(text)
			u, v := vm.find(text)
			assert c == u && d == v, 'find "${pattern}" on "${text}": (${c},${d}) vs (${u},${v})'
			for start in [0, 1, 3, text.len] {
				e, f := fast.find_from(text, start)
				s, t := vm.find_from(text, start)
				assert e == s && f == t, 'find_from(${start}) "${pattern}" on "${text}": (${e},${f}) vs (${s},${t})'
			}
		}
	}
	assert checked_literals > 50, 'expected many literal-only patterns, got ${checked_literals}'
}
