module types

// is_custom_integer distinguishes nonstandard widths from the existing scalar and 128-bit paths.
@[inline]
pub fn (p Primitive) is_custom_integer() bool {
	return p.props.has(.integer) && p.size !in [u16(0), 8, 16, 32, 64, 128]
}

// storage_bytes returns the minimum whole bytes needed to store the primitive.
// The platform int keeps its zero size marker until the target is selected.
pub fn (p Primitive) storage_bytes() int {
	return (int(p.size) + 7) / 8
}

// custom_integer_widths returns the distinct nonstandard widths in deterministic declaration order.
pub fn (tc &TypeChecker) custom_integer_widths() []int {
	if isnil(tc.type_interner) { return []int{} }
	table := tc.type_interner
	table.lock.rlock()
	defer { table.lock.runlock() }
	if !table.has_custom_integers { return []int{} }
	mut seen := map[int]bool{}
	for t in table.types {
		if t is Primitive && is_custom_integer(t) {
			seen[int(t.size)] = true
		}
	}
	mut widths := seen.keys()
	widths.sort()
	return widths
}

// integer_precision returns the logical bit width and signedness of an integer operand.
pub fn integer_precision(typ &Type) ?(int, bool) {
	t := unalias_type(typ)
	if t is Primitive && t.props.has(.integer) {
		return if t.size == 0 { platform_int_bits() } else { int(t.size) }, !t.props.has(.unsigned)
	}
	if t is USize || t is ISize { return platform_int_bits(), t is ISize }
	if t is Rune { return 32, true }
	return none
}

// is_custom_integer reports whether a value has a nonstandard integer width, through aliases.
@[inline]
pub fn is_custom_integer(typ &Type) bool {
	t := unalias_type(typ)
	return t is Primitive && t.props.has(.integer) && t.size !in [u16(0), 8, 16, 32, 64, 128]
}

// is_wide_custom_integer reports whether a value has a nonstandard integer
// width greater than 64 bits, through aliases.
@[inline]
pub fn is_wide_custom_integer(typ &Type) bool {
	t := unalias_type(typ)
	return t is Primitive && t.size > 64 && t.is_custom_integer()
}

// is_unsupported_float_custom_integer_mix reports whether two operands combine
// a floating-point type with a custom integer wider than 64 bits.
@[inline]
pub fn is_unsupported_float_custom_integer_mix(a &Type, b &Type) bool {
	clean_a := unalias_type(a)
	clean_b := unalias_type(b)
	return (is_wide_custom_integer(clean_a) && clean_b.is_float())
		|| (is_wide_custom_integer(clean_b) && clean_a.is_float())
}

fn width_can_widen(actual &Type, expected &Type) bool {
	a, a_signed := integer_precision(actual) or { return false }
	b, b_signed := integer_precision(expected) or { return false }
	return if a_signed == b_signed { a <= b } else { b_signed && a < b }
}

// is_packed_integer reports whether the integer has byte-aligned compact storage.
pub fn is_packed_integer(typ &Type) bool {
	t := unalias_type(typ)
	if t !is Primitive || !is_custom_integer(t) { return false }
	bytes := (int(t.size) + 7) / 8
	return bytes !in [1, 2, 4] && bytes % 8 != 0
}

// packed_bytes returns the complete storage size, with padding only at the end.
pub fn (a ArrayFixed) packed_bytes() int {
	width, _ := integer_precision(a.elem_type) or { return 0 }
	return (a.len * width + 7) / 8
}
