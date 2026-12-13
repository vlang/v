type Namable = string | charptr

fn takes_name(name Namable) bool {
	if name is charptr {
		return name == unsafe { nil }
	}
	return false
}

fn test_sumtype_with_single_pointer_variant_accepts_unsafe_nil() {
	assert takes_name(unsafe { nil })
}

type Alias1 = &int
type Alias2 = &string
type Qwe = Alias1 | Alias2

fn test_pointer_alias_variants_keep_pointer_identity() {
	integer := 73
	text := 'alias'
	first := Qwe(Alias1(&integer))
	second := Qwe(Alias2(&text))
	assert first is Alias1
	assert second is Alias2
	assert *(first as Alias1) == integer
	assert *(second as Alias2) == text
}

struct MatchEntry[T] {
	value T
}

type MatchValue = MatchEntry[int] | &MatchEntry[int] | &&MatchEntry[int]

fn reference_match_value(value MatchValue) int {
	return match value {
		MatchEntry[int] { value.value }
		&MatchEntry[int] { value.value + 10 }
		&&MatchEntry[int] { (**value).value + 20 }
	}
}

fn test_generic_reference_patterns_preserve_pointer_depth() {
	entry := MatchEntry[int]{1}
	pointer := &entry
	values := [MatchValue(entry), MatchValue(pointer), MatchValue(&pointer)]
	expected := [1, 11, 21]
	for index, value in values {
		assert reference_match_value(value) == expected[index]
	}
}

type PointerValue = int | []PointerValue | map[string]PointerValue

fn test_sumtype_cast_from_map_value_reference() {
	unsafe {
		mut table := &map[string]PointerValue{}
		table['answer'] = 42
		value := PointerValue(table)
		result := value as map[string]PointerValue
		assert (result['answer'] or { panic('missing answer') }) == PointerValue(42)
	}
}

fn test_sumtype_cast_from_array_value_reference() {
	array := &[PointerValue(42)]
	value := PointerValue(array)
	assert (value as []PointerValue)[0] == PointerValue(42)
}

fn test_sumtype_cast_from_int_value_reference() {
	answer := 42
	value := PointerValue(&answer)
	assert (value as int) == 42
}
