struct Struct {
	f1 string
	f2 int
	f3 bool
	f4 f64
}

struct StructWithFieldsOfOptional {
	f1 ?string
	f2 ?int
	f3 ?bool
	f4 ?f64
}

struct StructWithFieldsOfOptionalArray {
	f1 []?string
	f2 []?int
	f3 []?bool
	f4 []?f64
}

fn test_struct_with_fields_of_optional() {
	v1 := StructWithFieldsOfOptional{
		f1: ?string('a')
		f2: ?int(1)
		f3: ?bool(true)
		f4: ?f64(1.1)
	}
	v2 := Struct{
		f1: v1.f1 or { '' }
		f2: v1.f2 or { 0 }
		f3: v1.f3 or { false }
		f4: v1.f4 or { 0.0 }
	}
	assert v2.f1 == 'a'
	assert v2.f2 == 1
	assert v2.f3 == true
	assert v2.f4 == 1.1
}

fn test_struct_with_fields_of_optional_array() {
	v1 := StructWithFieldsOfOptionalArray{
		f1: [?string('a'), 'b']
		f2: [?int(1), 2]
		f3: [?bool(true), false]
		f4: [?f64(1.1), 2.2]
	}
	v2 := Struct{
		f1: v1.f1[0] or { '' }
		f2: v1.f2[0] or { 0 }
		f3: v1.f3[0] or { false }
		f4: v1.f4[0] or { 0.0 }
	}
	assert v2.f1 == 'a'
	assert v2.f2 == 1
	assert v2.f3 == true
	assert v2.f4 == 1.1
}

struct Element {
	a int
}

@[noinit]
struct RawElement {
mut:
	// tag Tag
	content       []u8
	default_value ?Element
}

fn test_optional_noinit_struct_default() {
	a := ?RawElement{}
	dump(a)
}

struct Foo {
	x ?string
}

fn test_init_with_optional_string() {
	x := ?string('hi')
	foo := Foo{
		x: x
	}
	assert foo.x? == 'hi'
}

fn test_init_with_none_string() {
	x := ?string(none)
	foo := Foo{
		x: x
	}
	assert foo.x == none
}

struct Number {
	natural ?string
	integer string
}

fn number(n int) Number {
	return if n >= 0 { // a single return here
		Number{
			natural: '${n}'
			integer: '${n}'
		}
	} else {
		Number{
			integer: '${n}'
		}
	}
}

fn test_optional_field_in_if_expression() {
	mut ret := []Number{}
	for n in [1, 0, -1] {
		ret << number(n)
	}
	assert ret[0] == Number{
		natural: ?string('1')
		integer: '1'
	}
	assert ret[1] == Number{
		natural: ?string('0')
		integer: '0'
	}
	assert ret[2] == Number{
		natural: ?string(none)
		integer: '-1'
	}
}
