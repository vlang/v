import os
import strings

type MyInt = int

const maxn = 100000

const byte_at_probe_arg = '--vtest-byte-at-out-of-bounds'

fn testsuite_begin() {
	if os.args.len != 2 || os.args[1] != byte_at_probe_arg {
		return
	}
	mut b := strings.new_builder(1)
	b.write_string('abc')
	println(b.byte_at(10))
	exit(0)
}

fn test_builder_byte_at_panics_out_of_bounds() {
	res := os.exec([os.executable(), byte_at_probe_arg])
	assert res.exit_code != 0
	assert res.output.contains('strings.Builder.byte_at'), res.output
}

fn test_sb() {
	mut sb := strings.new_builder(100)
	sb.write_string('hi')
	sb.write_string('!')
	sb.write_string('hello')
	assert sb.len == 8
	sb_end := sb.str()
	assert sb_end == 'hi!hello'
	assert sb.len == 0
	///
	sb = strings.new_builder(10)
	sb.write_string('a')
	sb.write_string('b')
	assert sb.len == 2
	assert sb.str() == 'ab'
	// Test interpolation optimization
	sb = strings.new_builder(10)
	x := 10
	y := MyInt(20)
	sb.writeln('x = ${x} y = ${y}')
	res := sb.str()
	assert res[res.len - 1] == `\n`
	println('"${res}"')
	assert res.trim_space() == 'x = 10 y = 20'

	sb = strings.new_builder(10)
	sb.write_string('x = ${x} y = ${y}')
	assert sb.str() == 'x = 10 y = 20'
	//$if !windows {
	sb = strings.new_builder(10)
	sb.write_string('123456')
	last_2 := sb.cut_last(2)
	assert last_2 == '56'
	final_sb := sb.str()
	assert final_sb == '1234'
	//}
	sb.clear()
	assert sb.str() == ''
}

fn test_big_sb() {
	mut sb := strings.new_builder(100)
	mut sb2 := strings.new_builder(10000)
	for i in 0 .. maxn {
		sb.writeln(i.str())
		sb2.write_string('+')
	}
	s := sb.str()
	// Scan the line boundaries without allocating a string for every number.
	mut start := 0
	mut line := 0
	for i, ch in s {
		if ch != `\n` {
			continue
		}
		match line {
			0 {
				assert s[start..i] == '0'
			}
			1 {
				assert s[start..i] == '1'
			}
			777 {
				assert s[start..i] == '777'
			}
			98765 {
				assert s[start..i] == '98765'
			}
			else {}
		}
		start = i + 1
		line++
	}
	assert line == maxn
	assert start == s.len
	assert !s.contains_u8(`\r`)
	assert sb2.len == maxn
}

fn test_byte_write() {
	mut sb := strings.new_builder(100)
	temp_str := 'byte testing'
	mut count := 0
	for word in temp_str {
		sb.write_u8(word)
		count++
		assert count == sb.len
	}
	sb_final := sb.str()
	assert sb_final == temp_str
}

fn test_strings_builder_reuse() {
	mut sb := strings.new_builder(256)
	sb.write_string('world')
	assert sb.str() == 'world'
	sb.write_string('hello')
	assert sb.str() == 'hello'
}

fn test_cut_to() {
	mut sb := strings.new_builder(16)
	sb.write_string('hello')
	assert sb.cut_to(3) == 'lo'
	assert sb.len == 3
	assert sb.cut_to(3) == ''
	assert sb.len == 3
	assert sb.cut_to(0) == 'hel'
	assert sb.cut_to(32) == ''
	assert sb.len == 0
}

fn test_write_rune() {
	mut sb := strings.new_builder(10)
	sb.write_rune(`h`)
	sb.write_rune(`e`)
	sb.write_rune(`l`)
	sb.write_rune(`l`)
	sb.write_rune(`o`)
	x := sb.str()
	assert x == 'hello'
}

fn test_write_runes() {
	mut sb := strings.new_builder(20)
	sb.write_runes([`h`, `e`, `l`, `l`, `o`])
	sb.write_rune(` `)
	sb.write_runes([`w`, `o`, `r`, `l`, `d`])
	x := sb.str()
	assert x == 'hello world'
}

fn test_ensure_cap() {
	mut sb := strings.new_builder(0)
	assert sb.cap == 0
	sb.ensure_cap(10)
	assert sb.cap >= 10
	old_cap := sb.cap
	sb.ensure_cap(10)
	assert sb.cap == old_cap
	sb.ensure_cap(15)
	assert sb.cap >= 15
	old_cap2 := sb.cap
	sb.ensure_cap(10)
	assert sb.cap == old_cap2
	sb.ensure_cap(-1)
	assert sb.cap == old_cap2
}

fn test_drain_builder() {
	mut sb := strings.new_builder(0)
	mut target_sb := strings.new_builder(0)
	assert sb.cap == 0
	assert target_sb.cap == 0

	sb.write_string('abc')
	assert sb.len == 3

	target_sb.drain_builder(mut sb, 0)
	assert sb.len == 0
	assert target_sb.len == 3
	assert target_sb.str() == 'abc'
}

@[manualfree]
fn sb_i64_str(n i64) string {
	mut sb := strings.new_builder(24)
	defer {
		unsafe { sb.free() }
	}
	sb.write_decimal(n)
	return sb.str()
}

fn test_write_decimal() {
	assert sb_i64_str(0) == '0'
	assert sb_i64_str(1) == '1'
	assert sb_i64_str(-1) == '-1'
	assert sb_i64_str(1001) == '1001'
	assert sb_i64_str(-1001) == '-1001'
	assert sb_i64_str(1234567890) == '1234567890'
	assert sb_i64_str(-1234567890) == '-1234567890'
	assert sb_i64_str(9223372036854775807) == '9223372036854775807'
	assert sb_i64_str(-9223372036854775807) == '-9223372036854775807'
	assert sb_i64_str(min_i64) == '-9223372036854775808'
	// runtime `min_i64` (parsed, not the constant), whose negation overflows i64:
	assert sb_i64_str('-9223372036854775808'.i64()) == '-9223372036854775808'
}

@[manualfree]
fn sb_u64_str(n u64) string {
	mut sb := strings.new_builder(24)
	defer {
		unsafe { sb.free() }
	}
	sb.write_u_decimal(n)
	return sb.str()
}

fn test_write_u_decimal() {
	assert sb_u64_str(0) == '0'
	assert sb_u64_str(1) == '1'
	assert sb_u64_str(1001) == '1001'
	assert sb_u64_str(1234567890) == '1234567890'
	assert sb_u64_str(u64(9223372036854775807)) == '9223372036854775807'
	// values above max_i64, which write_decimal(i64) cannot represent:
	assert sb_u64_str(u64(9223372036854775807) + 1) == '9223372036854775808'
	assert sb_u64_str(max_u64) == '18446744073709551615'
}

fn test_grow_len() {
	mut sb := strings.new_builder(10)
	assert sb.len == 0
	assert sb.cap == 10

	sb.write_string('0123456789')
	assert sb.len == 10

	unsafe { sb.grow_len(-5) }
	assert sb.len == 10
	assert sb.cap == 10

	unsafe { sb.grow_len(10) }
	assert sb.len == 20
	assert sb.cap == 20

	sb.ensure_cap(35)
	assert sb.len == 20
	assert sb.cap >= 35
	cap_after_ensure := sb.cap

	unsafe { sb.grow_len(5) }
	assert sb.len == 25
	assert sb.cap == cap_after_ensure
}

fn test_write_repeated_rune() {
	mut sb := strings.new_builder(20)
	sb.write_repeated_rune(`h`, 5)
	sb.write_repeated_rune(`w`, 5)
	sb.write_repeated_rune(`√`, 5)
	sb.write_rune(` `)
	x := sb.str()
	assert x == 'hhhhhwwwww√√√√√ '
}

fn test_try_write_string_only_within_capacity() {
	mut sb := strings.new_builder(4)
	// Empty writes always succeed, even with no spare capacity.
	assert sb.try_write_string('')
	assert sb.len == 0
	assert sb.try_write_string('abcd')
	assert sb.len == 4
	// At capacity: refused, and the buffer is unchanged.
	assert !sb.try_write_string('e')
	assert sb.len == 4
	assert sb.cap == 4
	assert sb.str() == 'abcd'
	// After growth the same write succeeds.
	mut sb2 := strings.new_builder(4)
	sb2.write_string('abcd')
	sb2.write_string('e') // grows the buffer
	assert sb2.try_write_string('f')
	assert sb2.str() == 'abcdef'
}

fn test_try_write_bytes_only_within_capacity() {
	mut sb := strings.new_builder(3)
	assert sb.try_write([u8(1), 2])
	assert !sb.try_write([u8(3), 4])
	assert sb.len == 2
	assert sb.try_write([u8(3)])
	assert sb.str().bytes() == [u8(1), 2, 3]
	// A builder slice shares its spare capacity with the parent, so it must
	// refuse rather than overwrite the parent's bytes.
	mut parent := strings.new_builder(8)
	parent.write_string('abcd')
	mut view := unsafe { parent[..] }
	unsafe { view.len = 2 }
	assert view.flags.has(.is_slice)
	assert view.cap > view.len
	assert !view.try_write_string('x')
	assert parent.str() == 'abcd'
}

fn test_try_write_string_rejects_when_source_grows_buffer() {
	mut sb := strings.new_builder(16)
	sb.write_string('hello')
	// The source aliases the builder's own spare capacity; a successful write
	// must still copy the correct bytes.
	src := sb[1..4].bytestr()
	assert sb.try_write_string(src)
	assert sb.str() == 'helloell'
}

struct IndentTest {
	param  strings.IndentParam
	input  string
	output string
}

// vfmt off
const indent_test_data = [
	IndentTest{
		input:  'User1 {
        name: "John"
        settings: {
            theme: "dark"
            language: "en"
        }
    }'
		output: 'User1 {
    name: "John"
    settings: {
        theme: "dark"
        language: "en"
    }
}'
	},
	IndentTest{
		input:  'User2{name:"John" settings:{theme:"dark" language:"en" hobbies:["reading","sports"]}}'
		output: 'User2{
    name:"John" settings:{
        theme:"dark" language:"en" hobbies:["reading","sports"]
    }
}'
	},
	IndentTest{
		input:  'message {text: "Hello {world}!" count: 5 nested: {data: "Test {inner}"}}'
		output: 'message {
    text: "Hello {world}!" count: 5 nested: {
        data: "Test {inner}"
    }
}'
	},
	IndentTest{
		input:  'if x > 0 {println("Positive") for i in 0..x {println(i) if i % 2 == 0 {println("even")}}} else {println("Not positive")}'
		output: 'if x > 0 {
    println("Positive") for i in 0..x {
        println(i) if i % 2 == 0 {
            println("even")
        }
    }
} else {
    println("Not positive")
}'
	},
	IndentTest{
		input:  'config{database:{host:"localhost" port:5432} server:{port:8080 routes:{api:"/api" static:"/static"}} log:{level:"info"}}'
		output: 'config{
    database:{
        host:"localhost" port:5432
    } server:{
        port:8080 routes:{
            api:"/api" static:"/static"
        }
    } log:{
        level:"info"
    }
}'
	},
	IndentTest{
		input:  "MyS{
    a: 0
    b: 0
    son: Son{
    k: ''
    m: ''
}
}
"
		output: "MyS{
    a: 0
    b: 0
    son: Son{
        k: ''
        m: ''
    }
}
"
	},
	IndentTest{
		input:  'config {message: "He said: \\"Hello World!\\"" code: "if (x) { return \\"value\\"; }"}'
		output: 'config {
    message: "He said: \\"Hello World!\\"" code: "if (x) { return \\"value\\"; }"
}'
	},
	IndentTest {
		input : 'data {text: "String with {curly braces} and \\"quotes\\"" nested: {value: "Inner \\"quoted\\" string"}}'
		output : 'data {
    text: "String with {curly braces} and \\"quotes\\"" nested: {
        value: "Inner \\"quoted\\" string"
    }
}'
	},
	IndentTest {
		input : 'escape {backslash: "Path: C:\\\\Users\\\\Test" newline: "Line1\\nLine2" tab: "Column1\\tColumn2"}'
		output : 'escape {
    backslash: "Path: C:\\\\Users\\\\Test" newline: "Line1\\nLine2" tab: "Column1\\tColumn2"
}'
	},
	IndentTest {
		input : 'nested {outer: "Outer \\"quote\\" with {braces}" inner: {value: "Inner string with \\\\backslash and \\"quotes\\""}}'
		output : 'nested {
    outer: "Outer \\"quote\\" with {braces}" inner: {
        value: "Inner string with \\\\backslash and \\"quotes\\""
    }
}'
	},
	IndentTest {
		input : 'complex {str1: "\\"Escaped quotes\\"" str2: "Backslash: \\\\" str3: "Mixed: \\"quoted\\" and \\\\backslash" regex: "Pattern: \\\\d+\\\\.\\\\d+"}'
		output : 'complex {
    str1: "\\"Escaped quotes\\"" str2: "Backslash: \\\\" str3: "Mixed: \\"quoted\\" and \\\\backslash" regex: "Pattern: \\\\d+\\\\.\\\\d+"
}'
	},
	IndentTest {
		input : 'json {data: "{\\"name\\": \\"John\\", \\"age\\": 30, \\"city\\": \\"New York\\"}"}'
		output : 'json {
    data: "{\\"name\\": \\"John\\", \\"age\\": 30, \\"city\\": \\"New York\\"}"
}'
	},
	IndentTest {
		input : 'code {function: "fn test() { if (x) { return \\\"value\\\"; } }" error: "Error: \\\"File not found\\\" at line 10"}'
		output : 'code {
    function: "fn test() { if (x) { return \\\"value\\\"; } }" error: "Error: \\\"File not found\\\" at line 10"
}'
	},
	IndentTest {
		input : 'multiline {message: "Line 1\\nLine 2\\nLine 3 with {braces}\\nLine 4 with \\\"quotes\\\""}'
		output : 'multiline {
    message: "Line 1\\nLine 2\\nLine 3 with {braces}\\nLine 4 with \\\"quotes\\\""
}'
	},
	IndentTest {
		input : 'extreme {str: "\\\\\\\\\\\\\\"Quadruple escaped\\\\\\\\\\\\\\""}'
		output : 'extreme {
    str: "\\\\\\\\\\\\\\"Quadruple escaped\\\\\\\\\\\\\\""
}'
	},
	IndentTest{
		param: strings.IndentParam {
			block_start: `[`
			block_end: `]`
		}
		input:  'message [text: "Hello {world}!" count: 5 nested: [data: "Test {inner}"]]'
		output: 'message [
    text: "Hello {world}!" count: 5 nested: [
        data: "Test {inner}"
    ]
]'
	},
	IndentTest{
		param: strings.IndentParam {
			block_start: `[`
			block_end: `]`
			indent_char: `#`
		}
		input:  'message [text: "Hello {world}!" count: 5 nested: [data: "Test {inner}"]]'
		output: 'message [
####text: "Hello {world}!" count: 5 nested: [
########data: "Test {inner}"
####]
]'
	},
	IndentTest{
		param: strings.IndentParam {
			block_start: `[`
			block_end: `]`
			indent_char: `\t`
			indent_count: 2
		}
		input:  'message [text: "Hello {world}!" count: 5 nested: [data: "Test {inner}"]]'
		output: 'message [
\t\ttext: "Hello {world}!" count: 5 nested: [
\t\t\t\tdata: "Test {inner}"
\t\t]
]'
	},
	IndentTest{
		param: strings.IndentParam {
			block_start: `[`
			block_end: `]`
			indent_char: `#`
			indent_count: 1
			starting_level: 2
		}
		input:  'message [text: "Hello {world}!" count: 5 nested: [data: "Test {inner}"]]'
		output: '##message [
###text: "Hello {world}!" count: 5 nested: [
####data: "Test {inner}"
###]
##]'
	},
]

// vfmt on

fn test_builder_indent() {
	for t in indent_test_data {
		mut sb := strings.new_builder(256)
		sb.indent(t.input, t.param)
		assert sb.str() == t.output
	}
}

fn test_builder_indent_keeps_utf8_intact() {
	mut sb := strings.new_builder(64)
	sb.indent('héllo{x}', indent_count: 2)
	assert sb.str() == 'héllo{\n  x\n}'

	// 3 and 4 byte runes
	mut sb2 := strings.new_builder(64)
	sb2.indent('€😀{y}', indent_count: 2)
	assert sb2.str() == '€😀{\n  y\n}'
}

fn test_builder_indent_handles_quotes_and_escapes() {
	// An apostrophe inside a word does not open a string literal.
	mut sb := strings.new_builder(64)
	sb.indent("don't {x}", indent_count: 2)
	assert sb.str() == "don't {\n  x\n}"

	// A quote preceded by an escaped backslash is not escaped itself.
	mut sb2 := strings.new_builder(64)
	sb2.indent('"a\\\\" {x}', indent_count: 2)
	assert sb2.str() == '"a\\\\" {\n  x\n}'

	// An escaped quote does not close the string.
	mut sb3 := strings.new_builder(64)
	sb3.indent('"a\\"b" {x}', indent_count: 2)
	assert sb3.str() == '"a\\"b" {\n  x\n}'
}

fn test_builder_indent_tells_literal_prefixes_from_apostrophes() {
	for input, expected in {
		// The content of a prefixed string literal is preserved.
		"r'{a}'":        "r'{a}'"
		"b'{'":          "b'{'"
		"c'}' {b}":      "c'}' {\n  b\n}"
		"j'{a}'":        "j'{a}'"
		"js'{a}' {b}":   "js'{a}' {\n  b\n}"
		"x: r'{a}' {b}": "x: r'{a}' {\n  b\n}"
		"f{a:r'}'}":     "f{\n  a:r'}'\n}"
		// The same letters at the end of a longer word do not form a prefix.
		"her' {x}":      "her' {\n  x\n}"
		"_r' {x}":       "_r' {\n  x\n}"
		"njs' {x}":      "njs' {\n  x\n}"
		"it's {x}":      "it's {\n  x\n}"
		"{I'm {x}}":     "{\n  I'm {\n    x\n  }\n}"
	} {
		mut sb := strings.new_builder(64)
		sb.indent(input, indent_count: 2)
		assert sb.str() == expected, input
	}
}

// The UTF-8 encoding of U+FFFD, the replacement character.
const replacement = 'efbfbd'

struct ValidRune {
	r   rune
	hex string // the expected UTF-8 bytes
}

// Valid runes at both ends of every encoded length, and on both sides of the surrogate range.
const valid_runes = [
	ValidRune{
		r:   0x00
		hex: '00'
	},
	ValidRune{
		r:   0x41
		hex: '41'
	},
	ValidRune{
		r:   0x7f
		hex: '7f'
	},
	ValidRune{
		r:   0x80
		hex: 'c280'
	},
	ValidRune{
		r:   0x7ff
		hex: 'dfbf'
	},
	ValidRune{
		r:   0x800
		hex: 'e0a080'
	},
	ValidRune{
		r:   0xd7ff // the last rune before the surrogates
		hex: 'ed9fbf'
	},
	ValidRune{
		r:   0xe000 // the first rune after the surrogates
		hex: 'ee8080'
	},
	ValidRune{
		r:   0xfffd
		hex: 'efbfbd'
	},
	ValidRune{
		r:   0xffff
		hex: 'efbfbf'
	},
	ValidRune{
		r:   0x10000
		hex: 'f0908080'
	},
	ValidRune{
		r:   0x10ffff // the last valid rune
		hex: 'f48fbfbf'
	},
]

// Surrogate halves and values above 0x10FFFF are not Unicode scalar values.
const invalid_runes = [rune(0xd800), 0xdbff, 0xdc00, 0xdfff, 0x110000, 0x7fffffff, 0x80000000,
	rune(-1)]

fn hex_of(mut sb strings.Builder) string {
	return sb.str().hex()
}

fn test_write_rune_keeps_valid_runes() {
	for v in valid_runes {
		mut sb := strings.new_builder(8)
		sb.write_rune(v.r)
		assert hex_of(mut sb) == v.hex, 'rune 0x${u32(v.r):x}'
	}
	mut sb := strings.new_builder(8)
	sb.write_rune(`A`)
	sb.write_rune(`é`)
	sb.write_rune(`€`)
	sb.write_rune(`😀`)
	assert sb.str() == 'Aé€😀'
}

fn test_write_rune_writes_the_replacement_character_for_an_invalid_rune() {
	for r in invalid_runes {
		mut sb := strings.new_builder(8)
		sb.write_rune(r)
		assert sb.len == 3, 'rune 0x${u32(r):x}'
		assert hex_of(mut sb) == replacement, 'rune 0x${u32(r):x}'
	}
}

fn test_write_runes_keeps_valid_runes() {
	runes := valid_runes.map(it.r)
	expected := valid_runes.map(it.hex).join('')
	mut sb := strings.new_builder(8)
	sb.write_runes(runes)
	assert hex_of(mut sb) == expected
}

fn test_write_runes_writes_the_replacement_character_for_an_invalid_rune() {
	mut sb := strings.new_builder(8)
	sb.write_runes([rune(0x41), 0xd800, 0x42, 0x110000])
	assert sb.len == 8
	assert hex_of(mut sb) == '41' + replacement + '42' + replacement

	sb.write_runes(invalid_runes)
	assert sb.len == 3 * invalid_runes.len
	assert hex_of(mut sb) == replacement.repeat(invalid_runes.len)

	// An invalid rune does not disturb its neighbours.
	sb.write_runes([`a`, rune(0xdfff), `€`, rune(-1), `😀`])
	assert sb.str() == 'a' + [u8(0xef), 0xbf, 0xbd].bytestr() + '€' +
		[u8(0xef), 0xbf, 0xbd].bytestr() + '😀'
}

fn test_write_repeated_rune_keeps_valid_runes() {
	for v in valid_runes {
		mut sb := strings.new_builder(8)
		sb.write_repeated_rune(v.r, 3)
		assert hex_of(mut sb) == v.hex.repeat(3), 'rune 0x${u32(v.r):x}'
	}
}

fn test_write_repeated_rune_writes_the_replacement_character_for_an_invalid_rune() {
	for r in invalid_runes {
		mut sb := strings.new_builder(8)
		sb.write_repeated_rune(r, 1)
		assert hex_of(mut sb) == replacement, 'rune 0x${u32(r):x}'
		sb.write_repeated_rune(r, 4)
		assert sb.len == 12, 'rune 0x${u32(r):x}'
		assert hex_of(mut sb) == replacement.repeat(4), 'rune 0x${u32(r):x}'
		sb.write_repeated_rune(r, 0)
		sb.write_repeated_rune(r, -1)
		assert sb.len == 0, 'rune 0x${u32(r):x}'
	}
}

fn test_every_way_of_writing_a_rune_gives_the_same_bytes() {
	mut all := []rune{cap: valid_runes.len + invalid_runes.len}
	for v in valid_runes {
		all << v.r
	}
	all << invalid_runes
	for r in all {
		mut one := strings.new_builder(8)
		one.write_rune(r)
		mut many := strings.new_builder(8)
		many.write_runes([r])
		mut repeated := strings.new_builder(8)
		repeated.write_repeated_rune(r, 1)
		expected := hex_of(mut one)
		assert hex_of(mut many) == expected, 'rune 0x${u32(r):x}'
		assert hex_of(mut repeated) == expected, 'rune 0x${u32(r):x}'
		assert r.str().hex() == expected, 'rune 0x${u32(r):x}'
		assert [r].string().hex() == expected, 'rune 0x${u32(r):x}'
	}
}

fn test_str_and_free() {
	mut empty := strings.new_builder(0)
	assert unsafe { empty.str_and_free() } == ''
	assert empty.len == 0
	assert empty.cap == 0

	mut cleared := strings.new_builder(32)
	cleared.write_string('temp')
	cleared.clear()
	assert unsafe { cleared.str_and_free() } == ''
	assert cleared.len == 0
	assert cleared.cap == 0

	mut sb := strings.new_builder(16)
	sb.write_string('hello ')
	sb.write_decimal(42)
	res := unsafe { sb.str_and_free() }
	assert res == 'hello 42'
	assert sb.len == 0
	assert sb.cap == 0
	assert sb.data == unsafe { nil }
	// Builder remains safe to discard or reuse from empty state.
	sb.write_string('next')
	assert unsafe { sb.str_and_free() } == 'next'

	mut full := strings.new_builder(3)
	full.write_string('a\x00b')
	assert full.len == full.cap
	assert unsafe { full.str_and_free() } == 'a\x00b'
	assert full.cap == 0

	// Consuming a borrowed slice leaves its parent's storage intact.
	mut parent := strings.new_builder(8)
	parent.write_string('abcdef')
	mut slice_b := unsafe { parent[1..4] }
	assert unsafe { slice_b.str_and_free() } == 'bcd'
	assert unsafe { parent.str_and_free() } == 'abcdef'
}

fn test_builder_grow_zeroed() {
	mut sb := strings.new_builder(4)
	sb.write_string('ab')
	sb.grow_zeroed(3)!
	assert sb.len == 5
	assert sb.bytestr().bytes() == [u8(`a`), `b`, 0, 0, 0]
	sb.grow_zeroed(0)!
	assert sb.len == 5
	assert sb.bytestr().bytes() == [u8(`a`), `b`, 0, 0, 0]

	// Negative and overflowing growth return errors without changing the builder.
	if _ := sb.grow_zeroed(-1) {
		assert false, 'negative growth must fail'
	} else {
		assert err.msg().contains('negative length')
	}
	if _ := sb.grow_zeroed(max_int) {
		assert false, 'overflowing growth must fail'
	} else {
		assert err.msg().contains('length overflow')
	}
	assert sb.len == 5
	assert sb.bytestr().bytes() == [u8(`a`), `b`, 0, 0, 0]
}
