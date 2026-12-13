import shadowtypes

type A = int
type B = fn (i64) i64
type Display = f64

fn (value Display) str() string {
	return 'display:${f64(value)}'
}

struct C {
	n int
}

struct ShadowBox[A] {
	value A
}

fn (b ShadowBox[A]) get() A {
	return b.value
}

struct ShadowPair[B, C] {
	first  B
	second C
}

struct ShadowArray[A] {
	items []A
}

struct ShadowImported[D] {
	value D
}

struct ShadowAliasField[A] {
	value A
	label Display
}

fn stringify_field[T](value T) string {
	return '${value}'
}

fn test_generic_fields_shadow_same_named_aliases_and_structs() {
	box := ShadowBox[f64]{ value: 4.5 }
	assert '${box.get()}' == '4.5'
	assert '${box.value}' == '4.5'
	assert stringify_field(box.value) == '4.5'
	assert '${box}' == 'ShadowBox[f64]{\n    value: 4.5\n}'
	println(box.value)
	text := ShadowBox[string]{ value: 'four' }
	assert '${text.value}' == 'four'
	assert stringify_field(text.value) == 'four'
	println(text.value)
	pair := ShadowPair[i64, string]{ first: 4, second: 'x' }
	assert '${pair.first} ${pair.second}' == '4 x'
	assert stringify_field(pair.first) == '4'
	assert stringify_field(pair.second) == 'x'
	println(pair.first)
	println(pair.second)
	items := ShadowArray[f64]{ items: [4.5, 2.5] }
	assert '${items.items}' == '[4.5, 2.5]'
}

fn test_generic_field_parameter_shadows_imported_alias() {
	_ := shadowtypes.D(0)
	box := ShadowImported[f64]{ value: 4.5 }
	assert '${box.value}' == '4.5'
	assert stringify_field(box.value) == '4.5'
	assert '${box}' == 'ShadowImported[f64]{\n    value: 4.5\n}'
	println(box.value)
}

fn test_instantiated_generic_fields_preserve_intentional_aliases() {
	box := ShadowBox[Display]{ value: Display(4.5) }
	assert '${box.value}' == 'display:4.5'
	assert stringify_field[Display](box.value) == 'display:4.5'
	assert '${box}'.contains('value: display:4.5')
	field := ShadowAliasField[string]{ value: 'four', label: Display(4.5) }
	assert '${field.value}' == 'four'
	assert '${field.label}' == 'display:4.5'
	assert stringify_field[Display](field.label) == 'display:4.5'
}
