pub type Any = bool | int | map[string]Any | string

struct StringFieldStruct {
mut:
	val string
}

fn test_main() {
	struct_to_map_string()
}

fn map_from[T](t T) {
	$if T is $struct {
		$for field in T.fields {
			assert Any('string').str() == "Any('string')"
			assert t.$(field.name).str() == 'true'
			a := t.$(field.name)
			assert Any(a).str() == "Any('true')"
			assert Any(t.$(field.name)).str() == "Any('true')"
		}
	}
}

fn struct_to_map_string() {
	struct_type := StringFieldStruct{
		val: 'true'
	}
	map_from(struct_type)
}

struct StructType[T] {
mut:
	val T
}

fn sumtype_from_struct[T](t T) Any {
	mut value := Any{}
	$if T is $struct {
		$for field in T.fields {
			println(t.$(field.name))
			value = t.$(field.name)
			value = Any(t.$(field.name))
		}
	}
	return value
}

fn test_generic_struct_with_sumtype() {
	struct_type := StructType[string]{
		val: 'true'
	}
	struct_type2 := StructType[int]{
		val: 1
	}
	array_of_struct := [struct_type, struct_type]

	for variable in array_of_struct {
		assert sumtype_from_struct(variable) == Any('true')
	}

	array_of_struct2 := [struct_type2, struct_type2]

	for variable in array_of_struct2 {
		assert sumtype_from_struct(variable) == Any(1)
	}
}

fn map_from_struct[T](t T) map[string]Any {
	mut m := map[string]Any{}
	$if T is $struct {
		$for field in T.fields {
			key := field.name
			m[key] = t.$(field.name)
		}
	}
	return m
}

fn test_struct_to_map_string() {
	array_of_struct := [StructType[string]{
		val: 'true'
	}, StructType[string]{
		val: 'false'
	}]

	mut array_of_map := []Any{}

	for variable in array_of_struct {
		array_of_map << map_from_struct(variable)
	}

	println(array_of_map)
	assert array_of_map[0] == Any({
		'val': Any('true')
	})
	assert array_of_map[1] == Any({
		'val': Any('false')
	})
}

fn test_struct_to_map_bool() {
	array_of_struct := [StructType[bool]{
		val: true
	}, StructType[bool]{
		val: false
	}]

	mut array_of_map := []Any{}

	for variable in array_of_struct {
		array_of_map << map_from_struct(variable)
	}

	println(array_of_map)
	assert array_of_map[0] == Any({
		'val': Any(true)
	})
	assert array_of_map[1] == Any({
		'val': Any(false)
	})
}

// `T(v)` and `$zero(v.typ)` in `$for v in T.variants` must keep the variant's
// type: a literal zero alone is an `int`, `f64` or `string`, and was wrapped as
// another variant, or as no variant at all.

enum Color {
	red
	green
}

type MyStr = string

type Num = i32 | f32 | u8 | Color | string

type Named = MyStr | string

struct Point {
	x int
}

type Spot = Point

type Place = Point | Spot

type Collections = []Spot | map[string]Spot

fn inferred_zero_type[T](_ T) string {
	return typeof(T).name
}

fn inferred_variant_zero_types[T]() []string {
	mut names := []string{}
	$for variant in T.variants {
		zero := $zero(variant.typ)
		names << inferred_zero_type(zero)
	}
	return names
}

fn test_variant_zero_preserves_nested_aliases_during_inference() {
	expected := ['[]Spot', 'map[string]Spot']
	assert inferred_variant_zero_types[Collections]() == expected
	assert inferred_variant_zero_types[Place]() == ['Point', 'Spot']
}

fn variant_cast_names[T]() []string {
	mut names := []string{}
	$for v in T.variants {
		value := T(v)
		names << value.type_name()
	}
	return names
}

fn variant_zero_names[T]() []string {
	mut names := []string{}
	$for v in T.variants {
		zero := $zero(v.typ)
		value := T(zero)
		names << value.type_name()
	}
	return names
}

fn test_variant_cast_keeps_the_variant_type() {
	assert variant_cast_names[Num]() == ['i32', 'f32', 'u8', 'Color', 'string']
	assert variant_cast_names[Named]() == ['MyStr', 'string']
}

fn test_variant_zero_keeps_the_variant_type() {
	assert variant_zero_names[Num]() == ['i32', 'f32', 'u8', 'Color', 'string']
	assert variant_zero_names[Named]() == ['MyStr', 'string']
}

fn variant_unaliased_names[T]() []string {
	mut names := []string{}
	$for v in T.variants {
		names << typeof(v.typ.unaliased_typ).name
		names << typeof($zero(v.typ.unaliased_typ)).name
	}
	return names
}

fn test_variant_cast_keeps_a_struct_alias() {
	assert variant_cast_names[Place]() == ['Point', 'Spot']
	assert variant_zero_names[Place]() == ['Point', 'Spot']
}

fn test_variant_unaliased_typ_names_the_base_type() {
	assert variant_unaliased_names[Place]() == ['Point', 'Point', 'Point', 'Point']
	assert variant_unaliased_names[Named]() == ['string', 'string', 'string', 'string']
}
