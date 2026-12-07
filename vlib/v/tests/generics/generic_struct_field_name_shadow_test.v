import generic_field_shadow

type A = int

fn (a A) str() string {
	return 'A(${int(a)})'
}

type B = fn (x i64) i64

struct C {
	n int
}

struct AliasShadowBox[A] {
	value A
}

struct FunctionShadowPair[B, T] {
	first  B
	second T
}

struct StructShadowBox[C] {
	value C
}

struct ImportedShadowBox[D] {
	value    D
	concrete generic_field_shadow.D
}

struct WrappedShadowBox[A] {
	values   []A
	lookup   map[string]A
	optional ?A
	fixed    [2]A
}

fn shadow_field_string[T](value T) string {
	return '${value}'
}

fn test_generic_struct_fields_shadow_module_type_names() {
	box := AliasShadowBox[f64]{ value: 4.5 }
	assert '${box.value}' == '4.5'
	assert shadow_field_string(box.value) == '4.5'
	assert box.str().contains('value: 4.5')
	text := AliasShadowBox[string]{ value: 'four' }
	assert text.value.str() == 'four'
	assert text.str().contains("value: 'four'")
	alias_box := AliasShadowBox[A]{ value: A(4) }
	assert '${alias_box.value}' == 'A(4)'

	pair := FunctionShadowPair[i64, string]{ first: 4, second: 'x' }
	assert '${pair.first} ${pair.second}' == '4 x'
	assert shadow_field_string(pair.first) == '4'
	struct_box := StructShadowBox[f64]{ value: 4.5 }
	assert struct_box.value.str() == '4.5'
	assert shadow_field_string(struct_box.value) == '4.5'
}

fn test_generic_struct_fields_shadow_imported_aliases() {
	box := ImportedShadowBox[f64]{ value: 4.5, concrete: generic_field_shadow.D(7) }
	assert '${box.value}' == '4.5'
	assert shadow_field_string(box.value) == '4.5'
	assert box.str().contains('value: 4.5')
	assert box.concrete == generic_field_shadow.D(7)
	foreign := generic_field_shadow.Box[f64]{ value: 4.5 }
	assert shadow_field_string(foreign.value) == '4.5'
}

fn test_generic_struct_wrapped_fields_shadow_aliases() {
	box := WrappedShadowBox[f64]{
		values:   [4.5]
		lookup:   {
			'x': 4.5
		}
		optional: 4.5
		fixed:    [4.5, 5.5]!
	}
	assert '${box.values}' == '[4.5]'
	assert '${box.lookup}' == "{'x': 4.5}"
	assert '${box.optional}' == 'Option(4.5)'
	assert '${box.fixed}' == '[4.5, 5.5]'
	assert shadow_field_string(box.values[0]) == '4.5'
}
