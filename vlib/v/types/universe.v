@[has_globals]
module types

import v.flat

// platform_int_c_type is the C spelling emitted for V's platform-width `int`
// (the `Primitive` with size 0). `int` is 64-bit on 64-bit targets and 32-bit
// on 32-bit targets, so it lowers to `i64` or `i32` respectively. It defaults to
// the 64-bit spelling so self-host and the C-backend unit tests work before a
// target is configured; `set_platform_int_bits` updates it for cross builds.
__global platform_int_c_type = 'i64'

// platform_int_width is the bit width of V's platform `int` on the target that
// the program is checked for. It is kept apart from the C spelling, because
// portable C (`-os cross`) spells `int` with `portable_int_c_type`, whatever
// the width it was checked for.
__global platform_int_width = 64

// portable_int_c_type is the C spelling of V's `int` in portable C (`-os cross`).
// The generated C defines it as `i64` or `i32` from the width of the C compiler's
// target, so one portable file serves 64-bit and 32-bit hosts. Being a name of
// its own, it also keeps `int` apart from both `i64` and `i32` in the C type
// names derived from it (`Array_fixed___v_int_4`, `multi_return___v_int_string`).
pub const portable_int_c_type = '__v_int'

// set_platform_int_bits selects the C spelling for the platform `int` from the
// target pointer width. The driver calls this once, before checking or code
// generation, so every `c_type` lowering agrees on the width.
pub fn set_platform_int_bits(bits int) {
	platform_int_width = if bits == 32 { 32 } else { 64 }
	platform_int_c_type = if bits == 32 { 'i32' } else { 'i64' }
}

// set_portable_platform_int makes `int` lower to `portable_int_c_type`, for
// portable C whose consumer decides the width. Call it after
// `set_platform_int_bits`, which still sets the width that checking uses.
pub fn set_portable_platform_int() {
	platform_int_c_type = portable_int_c_type
}

// platform_int_c_spelling returns the C spelling that `int` lowers to.
pub fn platform_int_c_spelling() string {
	return platform_int_c_type
}

// platform_int_bits returns the bit width of V's platform `int` (64 or 32),
// used for literal-overflow and range checks so they match the emitted width.
pub fn platform_int_bits() int {
	return platform_int_width
}

pub const bool_ = Primitive{
	props: .boolean
}
pub const int_ = Primitive{
	props: .integer
}
pub const i8_ = Primitive{
	props: .integer
	size:  8
}
pub const i16_ = Primitive{
	props: .integer
	size:  16
}
pub const i32_ = Primitive{
	props: .integer
	size:  32
}
pub const i64_ = Primitive{
	props: .integer
	size:  64
}
pub const u8_ = Primitive{
	props: .integer | .unsigned
	size:  8
}
pub const u16_ = Primitive{
	props: .integer | .unsigned
	size:  16
}
pub const u32_ = Primitive{
	props: .integer | .unsigned
	size:  32
}
pub const u64_ = Primitive{
	props: .integer | .unsigned
	size:  64
}
pub const i128_ = Primitive{
	props: .integer
	size:  128
}
pub const u128_ = Primitive{
	props: .integer | .unsigned
	size:  128
}
pub const f16b_ = Primitive{
	props: .float
	size:  16
}
pub const f32_ = Primitive{
	props: .float
	size:  32
}
pub const f64_ = Primitive{
	props: .float
	size:  64
}
pub const string_ = String{}
pub const char_ = Char{}
pub const rune_ = Rune{}
pub const isize_ = ISize{}
pub const uint_ = USize{}
pub const usize_ = USize{}
pub const void_ = Void{}
pub const nil_ = Nil{}
pub const none_ = None{}
pub const voidptr_ = Pointer{
	base_type: &builtin_void_type
}
pub const charptr_ = Pointer{
	base_type: &builtin_char_type
}
pub const byteptr_ = Pointer{
	base_type: &builtin_u8_type
}

// Reuse immutable builtin payloads instead of boxing a new sum value for every lookup.
const builtin_bool_type = Type(bool_)
const builtin_int_type = Type(int_)
const builtin_i8_type = Type(i8_)
const builtin_i16_type = Type(i16_)
const builtin_i32_type = Type(i32_)
const builtin_i64_type = Type(i64_)
const builtin_u8_type = Type(u8_)
const builtin_u16_type = Type(u16_)
const builtin_u32_type = Type(u32_)
const builtin_u64_type = Type(u64_)
const builtin_i128_type = Type(i128_)
const builtin_u128_type = Type(u128_)
const builtin_f16b_type = Type(f16b_)
const builtin_f32_type = Type(f32_)
const builtin_f64_type = Type(f64_)
const builtin_string_type = Type(string_)
const builtin_char_type = Type(char_)
const builtin_rune_type = Type(rune_)
const builtin_isize_type = Type(isize_)
const builtin_usize_type = Type(usize_)
const builtin_void_type = Type(void_)
const builtin_nil_type = Type(nil_)
const builtin_none_type = Type(none_)
const builtin_voidptr_type = Type(voidptr_)
const builtin_charptr_type = Type(charptr_)
const builtin_byteptr_type = Type(byteptr_)

// is_builtin_type_name reports whether name is one of V's builtin type names.
pub fn is_builtin_type_name(name string) bool {
	if flat.is_custom_integer_name(name) { return true }
	return match name.len {
		2 { name in ['i8', 'u8'] }
		3 { name in ['int', 'i16', 'i32', 'i64', 'u16', 'u32', 'u64', 'f32', 'f64', 'map', 'nil'] }
		4 { name in ['bool', 'char', 'i128', 'rune', 'u128', 'uint', 'void', 'none', 'f16b'] }
		5 { name in ['isize', 'usize', 'array'] }
		6 { name == 'string' }
		7 { name in ['voidptr', 'charptr', 'byteptr'] }
		else { false }
	}
}

// is_builtin_type_name_id reports whether an interned source spelling names a builtin type.
// Source spelling IDs are distinct from checker-local semantic TypeId values.
pub fn is_builtin_type_name_id(name_id u32) bool {
	return flat.source_type_shape(name_id).has(.builtin_alias)
		|| name_id in [qualify_source_type_map, flat.source_type_nil, flat.source_type_char,
			qualify_source_type_i128, qualify_source_type_u128, flat.source_type_none,
			qualify_source_type_array]
}

// builtin_type_value returns the Type for a known builtin type name.
pub fn builtin_type_value(name string) Type {
	return match name {
		'bool' { builtin_bool_type }
		'int' { builtin_int_type }
		'i8' { builtin_i8_type }
		'i16' { builtin_i16_type }
		'i32' { builtin_i32_type }
		'i64' { builtin_i64_type }
		'u8' { builtin_u8_type }
		'u16' { builtin_u16_type }
		'u32' { builtin_u32_type }
		'u64' { builtin_u64_type }
		'i128' { builtin_i128_type }
		'u128' { builtin_u128_type }
		'f16b' { builtin_f16b_type }
		'f32' { builtin_f32_type }
		'f64' { builtin_f64_type }
		'string' { builtin_string_type }
		'char' { builtin_char_type }
		'rune' { builtin_rune_type }
		'isize' { builtin_isize_type }
		'uint', 'usize' { builtin_usize_type }
		'void' { builtin_void_type }
		'voidptr' { builtin_voidptr_type }
		'array' {
			Type(Array{
				elem_type: new_type_reference(Type(Void{}))
			})
		}
		'charptr' { builtin_charptr_type }
		'byteptr' { builtin_byteptr_type }
		'nil' { builtin_nil_type }
		'none' { builtin_none_type }
		else { integer_type_or_unknown(name) }
	}
}

// builtin_type_value_id returns the Type for an exact interned builtin source spelling.
// Source spelling IDs are distinct from checker-local semantic TypeId values.
pub fn builtin_type_value_id(name_id u32) Type {
	return match name_id {
		flat.source_type_bool { builtin_bool_type }
		flat.source_type_int { builtin_int_type }
		flat.source_type_i8 { builtin_i8_type }
		flat.source_type_i16 { builtin_i16_type }
		flat.source_type_i32 { builtin_i32_type }
		flat.source_type_i64 { builtin_i64_type }
		flat.source_type_u8 { builtin_u8_type }
		flat.source_type_u16 { builtin_u16_type }
		flat.source_type_u32 { builtin_u32_type }
		flat.source_type_u64 { builtin_u64_type }
		qualify_source_type_i128 { builtin_i128_type }
		qualify_source_type_u128 { builtin_u128_type }
		flat.source_type_f16b { builtin_f16b_type }
		flat.source_type_f32 { builtin_f32_type }
		flat.source_type_f64 { builtin_f64_type }
		flat.source_type_string { builtin_string_type }
		flat.source_type_char { builtin_char_type }
		flat.source_type_rune { builtin_rune_type }
		flat.source_type_isize { builtin_isize_type }
		qualify_source_type_uint, flat.source_type_usize { builtin_usize_type }
		flat.source_type_void { builtin_void_type }
		flat.source_type_voidptr { builtin_voidptr_type }
		qualify_source_type_array {
			Type(Array{
				elem_type: new_type_reference(Type(Void{}))
			})
		}
		flat.source_type_charptr { builtin_charptr_type }
		flat.source_type_byteptr { builtin_byteptr_type }
		flat.source_type_nil { builtin_nil_type }
		flat.source_type_none { builtin_none_type }
		else { integer_type_or_unknown(flat.source_type_name(name_id)) }
	}
}

// builtin_type returns the Type for a builtin type name, or none otherwise.
pub fn builtin_type(name string) ?Type {
	if is_builtin_type_name(name) {
		return builtin_type_value(name)
	}
	return none
}

fn integer_type_or_unknown(name string) Type {
	bits := flat.integer_width(name)
	if bits > 0 && name[0] == `[` {
		base := flat.packed_element(name)
		n := name[1..].all_before(']').int()
		return Type(ArrayFixed{ len: n, elem_type: new_type_reference(builtin_type_value(base)), is_packed: true })
	}
	if bits == 0 { return Type(Unknown{ reason: 'unknown builtin type' }) }
	return Type(Primitive{
		props: if name[0] == `u` { Properties.integer | .unsigned } else { Properties.integer }
		size:  bits
	})
}
