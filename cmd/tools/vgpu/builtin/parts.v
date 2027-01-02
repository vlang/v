module builtin

// The texts that V generates for arrays, maps, structs, sum types and options. The compiler
// describes the type of a value in a string:
//
// d, u, b, f, g, r   a signed or unsigned integer, bool, f64, f32 or rune
// s, t               a string with and without quotes
// c                  a rune without backticks
// C and a letter     a type with its own text function, as an index from `0`
// A T                an array with elements of the type T
// I size: T          an array that contains structs with this size in bytes
// P and a digit, T   an array of adjacent numbers. The digit is the logarithm of their size,
//                    plus 4 if they are signed
// M K V              a map
// O T, B T           an option, and one with its value in a box
// & T                a reference
// R Name{ a:P T }    a struct with its fields, without the spaces. The place P of a field is its
//                    offset in bytes, a ':', and 'i' for a struct or the digit of an array
// S Name( T U )      a sum type, in the order of its tags
// N Name( T          a field of an alias type

type PartText = fn (u64, u64) string

struct PartReader {
	description string
	functions   []PartText
mut:
	at int
}

// name reads the text in front of a character and skips both.
fn (mut r PartReader) name(stop u8) string {
	start := r.at
	for r.description[r.at] != stop {
		r.at++
	}
	r.at++
	return r.description[start..r.at - 1]
}

// kind reads the next letter.
fn (mut r PartReader) kind() u8 {
	r.at++
	return r.description[r.at - 1]
}

// skip passes the description of one type.
fn (mut r PartReader) skip() {
	match r.kind() {
		`C` {
			r.at++
		}
		`P` {
			r.at++
			r.skip()
		}
		`A`, `O`, `B`, `&` {
			r.skip()
		}
		`I` {
			r.name(`:`)
			r.skip()
		}
		`M` {
			r.skip()
			r.skip()
		}
		`N` {
			r.name(`(`)
			r.skip()
		}
		`R` {
			r.name(`{`)
			for r.description[r.at] != `}` {
				r.name(`:`)
				r.name(`:`)
				r.kind()
				r.skip()
			}
			r.at++
		}
		`S` {
			r.name(`(`)
			for r.description[r.at] != `)` {
				r.skip()
			}
			r.at++
		}
		else {}
	}
}

// generated tells whether V generates the lines of the next text.
fn (r PartReader) generated() bool {
	mut i := r.at
	for r.description[i] in [`O`, `B`, `&`] {
		i++
	}
	return r.description[i] in [`A`, `I`, `P`, `M`, `R`, `S`]
}

// number returns the text of a value that is not a string and has no parts.
fn (mut r PartReader) number(value u64) string {
	kind := r.kind()
	if kind == `C` {
		text := r.functions[int(r.kind() - `0`)]
		return text(value, value)
	}
	return match kind {
		`d` { i64(value).str() }
		`u` { value.str() }
		`b` {
			if value != 0 { 'true' } else { 'false' }
		}
		`f` { format_float(value, 0) }
		`c` { rune(u32(value)).str() }
		`g` { format_float(value & 0xffffffff, format_single) }
		else { '`' + rune(u32(value)).str() + '`' }
	}
}

fn memory_word(at u64) u64 {
	return unsafe { *(&u64(voidptr(at))) }
}

fn memory_number(at u64, size u8) u64 {
	address := voidptr(at)
	return unsafe {
		match size {
			`0` { u64(*(&u8(address))) }
			`1` { u64(*(&u16(address))) }
			`2` { u64(*(&u32(address))) }
			`4` { u64(i64(*(&i8(address)))) }
			`5` { u64(i64(*(&i16(address)))) }
			`6` { u64(i64(*(&i32(address)))) }
			else { *(&u64(address)) }
		}
	}
}

// text returns the text of the value in the slot at an address.
fn (mut r PartReader) text(slot u64) string {
	value := memory_word(slot)
	match r.description[r.at] {
		`s` {
			r.at++
			return "'" + unsafe { *(&string(voidptr(slot))) } + "'"
		}
		`t` {
			r.at++
			return unsafe { *(&string(voidptr(slot))) }.clone()
		}
		`A` {
			r.at++
			return r.elements(value)
		}
		`I` {
			r.at++
			return r.structs(value, r.name(`:`).u64())
		}
		`P` {
			r.at++
			return r.adjacent(value, r.kind())
		}
		`M` {
			r.at++
			return r.entries(value)
		}
		`O`, `B`, `&` {
			return r.pointee(slot, value)
		}
		`N` {
			r.at++
			name := r.name(`(`)
			return name + '(' + r.text(slot) + ')'
		}
		`R` {
			r.at++
			return r.fields(value)
		}
		`S` {
			r.at++
			return r.variant(value)
		}
		else {
			return r.number(value)
		}
	}
}

fn (mut r PartReader) elements(array u64) string {
	count, data := memory_word(array), memory_word(array + 8)
	start := r.at
	mut parts := []string{}
	for i in u64(0) .. count {
		r.at = start
		parts << r.text(data + 8 * i)
	}
	r.at = start
	r.skip()
	return '[' + parts.join(', ') + ']'
}

fn (mut r PartReader) structs(array u64, size u64) string {
	count, data := memory_word(array), memory_word(array + 8)
	start := r.at
	mut parts := []string{}
	for i in u64(0) .. count {
		r.at = start
		// The text of a struct needs a slot with its address.
		address := [data + size * i]!
		parts << r.text(u64(voidptr(&address[0])))
	}
	r.at = start
	r.skip()
	return '[' + parts.join(', ') + ']'
}

fn (mut r PartReader) adjacent(array u64, size u8) string {
	count, data := memory_word(array), memory_word(array + 8)
	shift := (size - `0`) & 3
	start := r.at
	mut parts := []string{}
	for i in u64(0) .. count {
		r.at = start
		parts << r.number(memory_number(data + (i << shift), size))
	}
	r.at = start
	r.skip()
	return '[' + parts.join(', ') + ']'
}

fn (mut r PartReader) entries(table u64) string {
	start := r.at
	mut parts := []string{}
	mut node := memory_word(table)
	for node != 0 {
		r.at = start
		key := r.text(node)
		parts << key + ': ' + r.text(node + 8)
		node = memory_word(node + 16)
	}
	r.at = start
	r.skip()
	r.skip()
	return '{' + parts.join(', ') + '}'
}

fn (mut r PartReader) pointee(slot u64, value u64) string {
	kind := r.kind()
	if value == 0 {
		r.skip()
		return if kind == `&` { '&nil' } else { 'Option(none)' }
	}
	text := r.text(if kind == `B` { value } else { slot })
	return if kind == `&` { '&' + text } else { 'Option(' + text + ')' }
}

fn (mut r PartReader) fields(record u64) string {
	mut text := r.name(`{`) + '{'
	mut count := 0
	for r.description[r.at] != `}` {
		text += '\n    ' + r.name(`:`) + ': '
		at := record + r.name(`:`).u64()
		storage := r.kind()
		generated := r.generated()
		// The text needs a slot with the value.
		value := [if storage == `i` { at } else { memory_number(at, storage) }]!
		part := r.text(u64(voidptr(&value[0])))
		text += if generated { part.replace('\n', '\n    ') } else { part }
		count++
	}
	r.at++
	return text + if count == 0 { '}' } else { '\n}' }
}

fn (mut r PartReader) variant(sum u64) string {
	name := r.name(`(`)
	tag := memory_word(sum)
	mut text := ''
	mut i := u64(0)
	for r.description[r.at] != `)` {
		if i == tag {
			text = r.text(sum + 8)
		} else {
			r.skip()
		}
		i++
	}
	r.at++
	return name + '(' + text + ')'
}

// parts_text returns the text of the value in the slot at an address.
fn parts_text(slot u64, description string, functions []PartText) string {
	mut r := PartReader{
		description: description
		functions:   functions
	}
	return r.text(slot)
}
