module builtin

// The comparison of values that refer to other values of any depth. The compiler describes
// the types in a string with one definition per type. The first is the type of the operands:
//
// A T ;       an array with elements of the type T
// 0 T ;       an array of adjacent numbers. The digit is the logarithm of their size
// M K V ;     a map
// O T ; B T ; an option, and one with its value in a box
// R T U ;     a struct with its fields
// S T U ;     a sum type, in the order of its tags
//
// and a type in a definition is one of
//
// w, f, g, s  a value that equals the same bits, an f64, an f32 and a string
// C and i     a type with its own operator, as an index from `0`
// @ and i     the definition with the index i from `0`

type PartEqual = fn (u64, u64) bool

struct EqualReader {
	description string
	starts      []int
	functions   []PartEqual
}

// after_type returns the index behind a type in a definition.
fn after_type(description string, at int) int {
	return at + if description[at] in [`C`, `@`] { 2 } else { 1 }
}

// item tells whether the values of the type at an index are equal in the slots at two addresses.
fn (r &EqualReader) item(at int, a u64, b u64) bool {
	kind := r.description[at]
	if kind == `s` {
		return unsafe { *(&string(voidptr(a))) == *(&string(voidptr(b))) }
	}
	if kind == `f` {
		return unsafe { *(&f64(voidptr(a))) == *(&f64(voidptr(b))) }
	}
	if kind == `g` {
		return unsafe { *(&f32(voidptr(a))) == *(&f32(voidptr(b))) }
	}
	if kind == `w` {
		return memory_word(a) == memory_word(b)
	}
	index := int(r.description[at + 1] - `0`)
	if kind == `C` {
		equal := r.functions[index]
		return equal(memory_word(a), memory_word(b))
	}
	return r.value(r.starts[index], a, b)
}

// value does the same for the definition at an index.
fn (r &EqualReader) value(at int, a u64, b u64) bool {
	kind := r.description[at]
	x := memory_word(a)
	y := memory_word(b)
	if x == 0 || y == 0 {
		return x == y
	}
	match kind {
		`A` {
			return r.elements(at + 1, x, y)
		}
		`M` {
			return r.entries(at + 1, x, y)
		}
		`O` {
			return r.item(at + 1, a, b)
		}
		`B` {
			return r.item(at + 1, x, y)
		}
		`R` {
			return r.fields(at + 1, x, y)
		}
		`S` {
			return r.variant(at + 1, x, y)
		}
		else {
			return r.numbers(at + 1, kind, x, y)
		}
	}
}

fn (r &EqualReader) elements(at int, a u64, b u64) bool {
	count := memory_word(a)
	if count != memory_word(b) {
		return false
	}
	for i in u64(1) .. count + 1 {
		if !r.item(at, a + 8 * i, b + 8 * i) {
			return false
		}
	}
	return true
}

fn (r &EqualReader) numbers(at int, size u8, a u64, b u64) bool {
	count := memory_word(a)
	if count != memory_word(b) {
		return false
	}
	shift := size - `0`
	for i in u64(0) .. count {
		offset := 8 + (i << shift)
		equal := if r.description[at] == `g` {
			r.item(at, a + offset, b + offset)
		} else {
			memory_number(a + offset, size) == memory_number(b + offset, size)
		}
		if !equal {
			return false
		}
	}
	return true
}

// entries looks up every key of a in b. The order of the entries does not matter.
fn (r &EqualReader) entries(at int, a u64, b u64) bool {
	if memory_word(a + 8) != memory_word(b + 8) {
		return false
	}
	value_type := after_type(r.description, at)
	mut node := memory_word(a)
	mut other := memory_word(b)
	for node != 0 {
		// Maps with the same history have the same order.
		if other == 0 || !r.item(at, node, other) {
			other = memory_word(b)
			for other != 0 && !r.item(at, node, other) {
				other = memory_word(other + 16)
			}
			if other == 0 {
				return false
			}
		}
		if !r.item(value_type, node + 8, other + 8) {
			return false
		}
		node = memory_word(node + 16)
		other = memory_word(other + 16)
	}
	return true
}

fn (r &EqualReader) fields(start int, a u64, b u64) bool {
	mut at := start
	mut offset := u64(0)
	for r.description[at] != `;` {
		if !r.item(at, a + offset, b + offset) {
			return false
		}
		at = after_type(r.description, at)
		offset += 8
	}
	return true
}

fn (r &EqualReader) variant(start int, a u64, b u64) bool {
	tag := memory_word(a)
	if tag != memory_word(b) {
		return false
	}
	mut at := start
	for _ in u64(0) .. tag {
		at = after_type(r.description, at)
	}
	return r.item(at, a + 8, b + 8)
}

// parts_equal tells whether the values of the first type in a description are equal in two slots.
fn parts_equal(a u64, b u64, description string, functions []PartEqual) bool {
	mut starts := []int{}
	mut at := 0
	for at < description.len {
		starts << at
		at++
		for description[at] != `;` {
			at = after_type(description, at)
		}
		at++
	}
	r := EqualReader{
		description: description
		starts:      starts
		functions:   functions
	}
	equal := r.value(0, a, b)
	unsafe {
		starts.free()
		functions.free()
	}
	return equal
}
