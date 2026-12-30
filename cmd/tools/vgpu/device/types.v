module device

// Scalar union fields overlap at byte zero. Keep the width in the low
// nibble and the signed-load flag separately from the expression type.
// For example, rune is a four-byte field but uses an int expression slot.
const signed_member = u32(16)
const union_member = u32(128)

@[noinline]
fn scalar_layout(src []u8, t Token) u32 {
	if spelling(src, t, 'u8') || spelling(src, t, 'bool') { return 1 }
	if spelling(src, t, 'i8') { return signed_member + 1 }
	if spelling(src, t, 'u16') { return 2 }
	if spelling(src, t, 'i16') { return signed_member + 2 }
	if spelling(src, t, 'u32') || spelling(src, t, 'f32') { return 4 }
	if spelling(src, t, 'i32') || spelling(src, t, 'rune') { return signed_member + 4 }
	if spelling(src, t, 'u64') || spelling(src, t, 'uint') || spelling(src, t, 'i64')
		|| spelling(src, t, 'int') || spelling(src, t, 'isize') || spelling(src, t, 'f64')
		|| spelling(src, t, 'voidptr') {
		return 8
	}
	return 0
}

fn scalar_name(src []u8, t Token) bool {
	return scalar_layout(src, t) != 0 || spelling(src, t, 'string')
}

// A zero next index signals a malformed or unsupported predicate.
struct TypeTest {
	next    u32
	enabled bool
}

fn type_category(src []u8, actual Token, category Token) u32 {
	floating := spelling(src, actual, 'f32') || spelling(src, actual, 'f64')
	pointer := spelling(src, actual, 'voidptr')
	if spelling(src, category, 'pointer') { return u32(pointer) }
	if spelling(src, category, 'float') { return u32(floating) }
	if spelling(src, category, 'int') {
		return u32(!pointer && !floating && !spelling(src, actual, 'bool') && !spelling(src, actual, 'string'))
	}
	return 2
}

// Compare spellings before lowering the type to a register representation.
// Scalar functions forward the original argument token. Expanded templates
// already have the concrete name in place of their type parameter.
@[noinline]
fn type_test(src []u8, tokens []Token, key u32, param u32, binding u32) TypeTest {
	mut actual := tokens[key]
	if binding != 0 && same_spelling(src, actual, tokens[param]) {
		actual = tokens[binding]
	}
	if !scalar_name(src, actual) { return TypeTest{0, false} }
	mut i := key + 1
	invert := tokens[i].kind == `!`
	if invert { i++ }
	list := spelling(src, tokens[i], 'in')
	if !list && !spelling(src, tokens[i], 'is') { return TypeTest{0, false} }
	i++
	if list {
		if tokens[i].kind != `[` { return TypeTest{0, false} }
		i++
	}
	mut matched := false
	for tokens[i].kind != 0 {
		if tokens[i].kind == `$` {
			i++
			result := type_category(src, actual, tokens[i])
			if result == 2 { return TypeTest{0, false} }
			if result == 1 { matched = true }
		} else {
			if !scalar_name(src, tokens[i]) { return TypeTest{0, false} }
			if same_spelling(src, actual, tokens[i]) { matched = true }
		}
		i++
		if !list { return TypeTest{i, matched != invert} }
		if tokens[i].kind == `]` { return TypeTest{i + 1, matched != invert} }
		if tokens[i].kind != `,` { return TypeTest{0, false} }
		i++
	}
	return TypeTest{0, false}
}
