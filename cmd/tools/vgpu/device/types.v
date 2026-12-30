module device

// Scalar union fields overlap at byte zero. Keep the width in the low
// nibble and the signed-load flag separately from the expression type.
// For example, rune is a four-byte field but uses an int expression slot.
const signed_member = u32(16)
// A promoted field follows the direct field range. Union widths and
// signedness occupy a separate range above both.
const max_record_fields = u32(512)
const union_member = u32(2) * max_record_fields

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

// Keep the declaration id in a separate range from single references and
// opaque C pointees. A link addresses a slot containing a struct reference.
// Reserve 32 more 16-bit declaration ranges for alias-keyed maps.
const record_ref_base = u32(10 << 20)
const record_link_base = u32(1 << 30) + 65536
const record_link_limit = record_link_base + record_ref_base

const sum_value_base = u32(1 << 16)
const sum_ref_base = u32(3 << 16)

// Optional sums use the scalar range after optional enums. The existing
// sum box represents presence, and a null pointer represents absence.
const optional_sum_base = 10 * sum_value_base

fn optional_sum(t u32) bool {
	return t >= optional_sum_base && t < optional_sum_base + sum_value_base
}

fn optional_sum_payload(t u32) u32 {
	return sum_value_base + (t - optional_sum_base)
}

// The caller has already consumed the opening brace of an or block.
fn returns_none(src []u8, tokens []Token, i u32) bool {
	return spelling(src, tokens[i], 'return') && spelling(src, tokens[i + 1], 'none')
		&& tokens[i + 2].kind == `}`
}

// Both sum boxes and struct literals have stable storage after startup.
// Borrow that storage without adding another pointer indirection.
fn constant_reference(value u32, record_base u32, literal bool) u32 {
	if value >= sum_value_base && value < 2 * sum_value_base {
		return sum_ref_base + (value - sum_value_base)
	}
	if literal && value >= record_base && value < record_ref_base {
		return record_ref_base + (value - record_base)
	}
	return 0
}

fn record_link(t u32) bool {
	return t >= record_link_base && t < record_link_limit
}

fn link_target(t u32) u32 {
	return record_ref_base + (t - record_link_base)
}

fn indirect_store(tokens []Token, i u32) bool {
	return tokens[i].kind == `*` && tokens[i + 1].kind == u32(Kind.name) && tokens[i + 2].kind == `=`
}

struct LinkAddress {
	base         u32
	field        u32
	through_link bool
}

// Recognize &owner.field and &(*link).field. Leave indexed fields to the
// array address emitter. Zero denotes an unmatched address expression.
fn link_address(tokens []Token, i u32) LinkAddress {
	if tokens[i + 1].kind == u32(Kind.name) && tokens[i + 2].kind == `.`
		&& tokens[i + 3].kind == u32(Kind.name) && tokens[i + 4].kind != `[` {
		return LinkAddress{i + 1, i + 3, false}
	}
	if tokens[i + 1].kind == `(` && tokens[i + 2].kind == `*`
		&& tokens[i + 3].kind == u32(Kind.name) && tokens[i + 4].kind == `)`
		&& tokens[i + 5].kind == `.` && tokens[i + 6].kind == u32(Kind.name) {
		return LinkAddress{i + 3, i + 6, true}
	}
	return LinkAddress{0, 0, false}
}

// Optional flags are unset for this target. Each disjunct must explicitly
// test an optional flag, including the final one.
fn optional_guard_end(tokens []Token, first u32) u32 {
	mut i := first
	for tokens[i].kind == u32(Kind.name) && tokens[i + 1].kind == `?` {
		if tokens[i + 2].kind != u32(Kind.logical_or) { return i + 1 }
		i += 3
	}
	return 0
}

// A jump label must follow break or continue on the same line.
fn jump_label(src []u8, tokens []Token, i u32) u32 {
	if tokens[i + 1].kind != u32(Kind.name) { return 0 }
	mut pos := tokens[i].end
	for pos < tokens[i + 1].start {
		if src[pos] == 10 || src[pos] == 13 { return 0 }
		pos++
	}
	return i + 1
}
