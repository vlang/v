import json2

type EncodedInt = int

struct EncodedIntegerWidths {
	value int
	alias EncodedInt
	small i32
}

fn test_encode_int_preserves_its_width() {
	values := if sizeof(int) == 8 {
		[int(i64(2147483648)), int(i64(-2147483649)), int(max_i64), int(min_i64)]
	} else {
		[int(max_i32), int(min_i32)]
	}
	for value in values {
		expected := i64(value).str()
		assert json2.encode(value) == expected
		assert json2.encode(EncodedInt(value)) == expected
		assert json2.encode([value]) == '[${expected}]'
		assert json2.encode(map[string]int{
			'k': value
		}) == '{"k":${expected}}'
		assert json2.encode(EncodedIntegerWidths{value, EncodedInt(value), -3}) ==
			'{"value":${expected},"alias":${expected},"small":-3}'
		mut destination := 'prefix:'.bytes()
		json2.encode_append(value, mut destination)
		assert destination.bytestr() == 'prefix:${expected}'
	}
}

fn test_encode_i32_retains_its_limits() {
	assert json2.encode(max_i32) == '2147483647'
	assert json2.encode(min_i32) == '-2147483648'
}

// Like the removed `json` module, a rune is encoded as a JSON string of its
// character, and decoded from one.

type Letter = rune

struct RuneHolder {
	ch     rune
	chars  []rune
	opt    ?rune
	by_key map[string]rune
	letter Letter
}

struct NumberHolder {
	a u32
	b i32
	c int
}

fn test_encode_rune() {
	assert json2.encode(`a`) == '"a"'
	holder := RuneHolder{
		ch:     `é`
		chars:  [`x`, `😀`]
		opt:    `"`
		by_key: {
			'k': `\n`
		}
		letter: Letter(`z`)
	}
	assert json2.encode(holder) == '{"ch":"é","chars":["x","😀"],"opt":"\\"","by_key":{"k":"\\n"},"letter":"z"}'
	assert json2.encode(RuneHolder{ ch: `é` }, escape_unicode: true) == '{"ch":"\\u00e9","chars":[],"by_key":{},"letter":"\\u0000"}'
}

fn test_decode_rune() {
	holder := json2.decode[RuneHolder]('{"ch":"é","chars":["x","😀"],"opt":"q","by_key":{"k":"\\n"},"letter":"z"}')!
	assert holder.ch == `é`
	assert holder.chars == [`x`, `😀`]
	assert holder.opt? == `q`
	assert holder.by_key['k'] == `\n`
	assert holder.letter == Letter(`z`)
	assert json2.decode[rune]('"z"')! == `z`
	assert json2.decode[rune]('"xyz"')! == `x`
	assert json2.decode[rune]('""')! == rune(0)
	assert json2.decode[rune]('97')! == `a`
	original := RuneHolder{
		ch:    `ü`
		chars: [`1`]
		opt:   `?`
	}
	assert json2.decode[RuneHolder](json2.encode(original, escape_unicode: true))! == original
}

fn test_integers_stay_numbers() {
	numbers := NumberHolder{
		a: 4000000000
		b: -5
		c: 7
	}
	assert json2.encode(numbers) == '{"a":4000000000,"b":-5,"c":7}'
	assert json2.decode[NumberHolder]('{"a":4000000000,"b":-5,"c":7}')! == numbers
}

union NumberOrBytes {
	number u64
	bytes  [8]u8 @[skip]
}

fn test_encode_fixed_array() {
	assert json2.encode([u8(1), 2, 3]!) == '[1,2,3]'
}

fn test_encode_union_with_skipped_fixed_array_field() {
	decoded := json2.decode[NumberOrBytes]('{"number":256}')!

	unsafe {
		assert decoded.bytes == [u8(0), 1, 0, 0, 0, 0, 0, 0]!
	}
	assert json2.encode(decoded) == '{"number":256}'
}

struct RefArrayItem {
	a int
}

fn ref_array_item(value int, is_nil bool) &RefArrayItem {
	return if is_nil {
		unsafe { nil }
	} else {
		&RefArrayItem{
			a: value
		}
	}
}

fn test_json2_encode_array_of_references_with_nil() {
	value := [
		ref_array_item(1, false),
		ref_array_item(0, true),
		ref_array_item(2, false),
	]
	assert json2.encode(value) == '[{"a":1},null,{"a":2}]'
}
