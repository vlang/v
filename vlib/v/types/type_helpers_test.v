module types

import v.flat

fn test_unwrap_pointer_strips_one_layer() {
	pointer := Type(Pointer{
		base_type: &Type(int_)
	})
	assert unwrap_pointer(&pointer) == Type(int_)
	assert unwrap_pointer(&Type(int_)) == Type(int_)
	double := Type(Pointer{
		base_type: &pointer
	})
	assert unwrap_pointer(&double) is Pointer
}

fn test_unwrap_all_pointers_strips_every_layer() {
	triple := Type(Pointer{
		base_type: &Type(Pointer{
			base_type: &Type(Pointer{
				base_type: &Type(string_)
			})
		})
	})
	assert unwrap_all_pointers(&triple) == Type(string_)
	assert unwrap_all_pointers(&Type(bool_)) == Type(bool_)
}

fn test_generic_base_name_keeps_array_forms() {
	assert generic_base_name('Box[int]') == 'Box'
	assert generic_base_name('main.Box[string, int]') == 'main.Box'
	assert generic_base_name('int') == 'int'
	assert generic_base_name('') == ''
	// Fixed-array spellings start with the bracket and are kept verbatim.
	assert generic_base_name('[4]int') == '[4]int'
}

fn test_generic_base_type_id_reuses_interned_spellings() {
	box := flat.source_type_id('Box[int]')
	assert generic_base_type_id(box) == flat.source_type_id('Box')
	fixed := flat.source_type_id('[4]int')
	assert generic_base_type_id(fixed) == fixed
	plain := flat.source_type_id('int')
	assert generic_base_type_id(plain) == plain
}

fn test_unsigned_shift_result_type_keeps_signed_width() {
	assert unsigned_shift_result_type(Type(i8_)) == Type(u8_)
	assert unsigned_shift_result_type(Type(i16_)) == Type(u16_)
	assert unsigned_shift_result_type(Type(i32_)) == Type(u32_)
	assert unsigned_shift_result_type(Type(i64_)) == Type(u64_)
	assert unsigned_shift_result_type(Type(i128_)) == Type(u128_)
	// Unsigned values keep their own type.
	assert unsigned_shift_result_type(Type(u32_)) == Type(u32_)
	assert unsigned_shift_result_type(Type(u64_)) == Type(u64_)
	// Rune and isize have dedicated unsigned counterparts.
	assert unsigned_shift_result_type(Type(rune_)) == Type(u32_)
	assert unsigned_shift_result_type(Type(isize_)) == Type(usize_)
	assert unsigned_shift_result_type(Type(usize_)) == Type(usize_)
	// Non-integers are unchanged.
	assert unsigned_shift_result_type(Type(f32_)) == Type(f32_)
	assert unsigned_shift_result_type(Type(bool_)) == Type(bool_)
	assert unsigned_shift_result_type(Type(string_)) == Type(string_)
	// A custom signed width flips only the unsigned flag.
	custom := unsigned_shift_result_type(Type(Primitive{
		props: .integer
		size:  24
	}))
	if custom is Primitive {
		assert custom.props == .integer | .unsigned
		assert custom.size == 24
	} else {
		assert false, 'a custom signed integer stays a Primitive'
	}
	// Aliases follow their base type.
	alias := Type(Alias{
		name_id:   flat.source_type_id('Small')
		base_type: &Type(i8_)
	})
	assert unsigned_shift_result_type(alias) == Type(u8_)
}

fn test_unsigned_shift_result_type_uses_platform_int_width() {
	saved_bits := platform_int_bits()
	defer {
		set_platform_int_bits(saved_bits)
	}
	set_platform_int_bits(64)
	assert unsigned_shift_result_type(Type(int_)) == Type(u64_)
	set_platform_int_bits(32)
	assert unsigned_shift_result_type(Type(int_)) == Type(u32_)
}

fn test_type_name_covers_primitives_and_composites() {
	assert Type(void_).name() == 'void'
	assert Type(int_).name() == 'int'
	assert Type(i8_).name() == 'i8'
	assert Type(u128_).name() == 'u128'
	assert Type(f64_).name() == 'f64'
	assert Type(bool_).name() == 'bool'
	assert Type(string_).name() == 'string'
	assert Type(char_).name() == 'char'
	assert Type(rune_).name() == 'rune'
	assert Type(isize_).name() == 'isize'
	assert Type(usize_).name() == 'uint'
	assert Type(nil_).name() == 'nil'
	assert Type(none_).name() == 'none'
	assert Type(Unknown{ reason: 'why' }).name() == 'unknown'
	// Nominal names come from the interned spelling.
	item := flat.source_type_id('main.Item')
	assert Type(Struct{
		name_id: item
	}).name() == 'main.Item'
	assert Type(Enum{
		name_id: item
	}).name() == 'main.Item'
	// Composite names are rendered from their parts.
	assert Type(Pointer{
		base_type: &Type(int_)
	}).name() == '&int'
	assert Type(Array{
		elem_type: &Type(string_)
	}).name() == '[]string'
	assert Type(OptionType{
		base_type: &Type(int_)
	}).name() == '?int'
	assert Type(ResultType{
		base_type: &Type(int_)
	}).name() == '!int'
	assert Type(Map{
		key_type:   &Type(string_)
		value_type: &Type(int_)
	}).name() == 'map[string]int'
	assert Type(MultiReturn{
		types: [builtin_int_type, builtin_string_type]
	}).name() == '(int, string)'
	assert Type(FnType{}).name() == 'fn()'
}

fn test_type_predicates_classify_descriptors() {
	assert Type(Pointer{
		base_type: &Type(int_)
	}).is_pointer()
	assert !Type(int_).is_pointer()
	assert Type(string_).is_string()
	assert !Type(char_).is_string()
	for typ in [Type(int_), Type(u8_), Type(rune_), Type(isize_), Type(usize_)] {
		assert typ.is_integer(), typ.name()
	}
	for typ in [Type(bool_), Type(f32_), Type(string_), Type(nil_)] {
		assert !typ.is_integer(), typ.name()
	}
	assert Type(f32_).is_float()
	assert !Type(int_).is_float()
}

fn test_source_type_id_reuses_nominal_and_builtin_identities() {
	item := flat.source_type_id('main.Item')
	assert Type(Struct{
		name_id: item
	}).source_type_id() == item
	assert Type(Alias{
		name_id: item
	}).source_type_id() == item
	assert Type(Enum{
		name_id: item
	}).source_type_id() == item
	assert Type(Interface{
		name_id: item
	}).source_type_id() == item
	assert Type(SumType{
		name_id: item
	}).source_type_id() == item
	assert Type(int_).source_type_id() == flat.source_type_int
	assert Type(u8_).source_type_id() == flat.source_type_u8
	assert Type(usize_).source_type_id() == flat.source_type_uint
	assert Type(string_).source_type_id() == flat.source_type_string
	assert Type(void_).source_type_id() == flat.source_type_void
	assert Type(nil_).source_type_id() == flat.source_type_nil
	pointer := Type(Pointer{
		base_type: &Type(int_)
	})
	assert pointer.source_type_id() == flat.source_type_composition_one(.pointer,
		flat.source_type_int)
	assert pointer.name() == flat.source_type_name(pointer.source_type_id())
}

fn test_composite_source_ids_handle_more_parts_than_the_stack_buffer() {
	mut params := []FnParam{cap: 17}
	for i in 0 .. 17 {
		params << FnParam{
			typ: &Type(Primitive{
				props: .integer
				size:  u16(8 + i)
			})
		}
	}
	first := Type(FnType{
		params:      params
		return_type: &Type(bool_)
	})
	second := Type(FnType{
		params:      params.clone()
		return_type: &Type(bool_)
	})
	assert first.source_type_id() == second.source_type_id()
	assert first.source_type_id() != Type(FnType{
		params:      params
		return_type: &Type(int_)
	}).source_type_id()
	assert first.name().starts_with('fn(')

	mut many := []Type{cap: 17}
	for _ in 0 .. 17 {
		many << builtin_int_type
	}
	multi := Type(MultiReturn{
		types: many
	})
	assert multi.source_type_id() == Type(MultiReturn{
		types: many.clone()
	}).source_type_id()
	assert multi.source_type_id() != Type(MultiReturn{
		types: many[..16].clone()
	}).source_type_id()
	assert multi.name().starts_with('(int, int')
}

// The per-variant helpers are used when a concrete descriptor (not a Type sum
// value) is handled, and must keep the interned identity.
fn test_nominal_variant_helpers_keep_the_interned_identity() {
	item := flat.source_type_id('main.Item')
	assert Alias{
		name_id: item
	}.name() == 'main.Item'
	assert Enum{
		name_id: item
	}.name() == 'main.Item'
	assert Interface{
		name_id: item
	}.name() == 'main.Item'
	assert Struct{
		name_id: item
	}.name() == 'main.Item'
	assert SumType{
		name_id: item
	}.name() == 'main.Item'
	assert Struct{
		name_id: item
	}.source_type_id() == item
	assert Alias{
		name_id: item
	}.source_type_id() == item
	assert Enum{
		name_id: item
	}.source_type_id() == item
	assert Interface{
		name_id: item
	}.source_type_id() == item
	assert SumType{
		name_id: item
	}.source_type_id() == item
}
