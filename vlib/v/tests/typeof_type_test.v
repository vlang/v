fn test_typeof_fn() {
	assert typeof[fn (s string, x u32) (int, f32)]().name == 'fn (string, u32) (int, f32)'
	assert typeof[fn (s string, x u32) ?(int, f32)]().name == 'fn (string, u32) ?(int, f32)'
	assert typeof[fn (s string, x u32) !(int, f32)]().name == 'fn (string, u32) !(int, f32)'
}

fn test_typeof_int() {
	assert typeof[int]().idx == 8
	assert typeof[int]().name == 'int'
}

fn test_typeof_u32() {
	assert typeof[u32]().idx == 13
	assert typeof[u32]().name == 'u32'
}

fn test_typeof_string() {
	assert typeof[string]().idx == 21
	assert typeof[string]().name == 'string'
}

fn test_typeof_option_type() {
	assert typeof[?string]().name == '?string'
}

fn test_typeof_result_type() {
	assert typeof[!string]().name == '!string'
}

fn test_typeof_array_type() {
	assert typeof[[]string]().name == '[]string'
}

fn test_typeof_map_type() {
	assert typeof[map[string]int]().name == 'map[string]int'
}

//

struct MyStruct {}

struct MyGenericStruct[T] {}

struct MyGenericStruct2[T, U] {}

fn test_typeof_struct_type() {
	assert typeof[MyStruct]().name == 'MyStruct'
	assert typeof[MyGenericStruct]().name == 'MyGenericStruct'
	assert typeof[MyGenericStruct[int]]().name == 'MyGenericStruct[int]'
	assert typeof[MyGenericStruct[string]]().name == 'MyGenericStruct[string]'
	assert typeof[MyGenericStruct2]().name == 'MyGenericStruct2'
	assert typeof[MyGenericStruct2[string, int]]().name == 'MyGenericStruct2[string, int]'
}

//

union MyUnion {
	x int
	s string
}

fn test_typeof_union_type() {
	assert typeof[MyUnion]().name == 'MyUnion'
}

//

type Abc = int | string

fn test_typeof_sumtype() {
	assert typeof[Abc]().name == 'Abc'
}

//

enum EFoo {
	a
	b
	c
}

fn test_typeof_enum() {
	assert typeof[EFoo]().name == 'EFoo'
}

//

type AnAlias = int

fn test_typeof_alias() {
	assert typeof[AnAlias]().name == 'AnAlias'
}

//

fn abc[T](x T) string {
	return typeof[T]().name
}

fn test_typeof_generic_type() {
	assert abc[int](123) == 'int'
	assert abc[string]('xyz') == 'string'
}

//

fn test_typeof_idx_comparison() {
	i := 123
	u := u32(5)
	assert typeof[int]().idx == typeof(i).idx
	assert typeof[u32]().idx == typeof(u).idx
}

fn test_typeof_name_of_a_type_name() {
	pi := 3.14
	type_ := typeof(pi).name
	assert typeof(type_).name == 'string'
	assert typeof(typeof(pi).name).name == 'string'
}

fn indirections[T](val T) int {
	return T.indirections
}

fn test_typeof_indirections() {
	a := 0
	assert typeof(a).indirections == 0
	assert indirections(a) == 0
	b := &a
	assert typeof(b).indirections == 1
	assert indirections(b) == 1
	c := [1]
	assert typeof(c).indirections == 0
	assert indirections(c) == 0
	d := &c
	assert typeof(d).indirections == 1
	assert indirections(d) == 1
}

struct Foo {
	a int
}

type Bar = Foo

type ArrBar = []Bar

fn test_typeof_unaliased_typ() {
	assert typeof[Bar]().unaliased_typ == typeof[Foo]().unaliased_typ
	assert typeof[int]().unaliased_typ != typeof[Foo]().unaliased_typ
	assert typeof[int]().unaliased_typ == typeof[int]().unaliased_typ
	assert typeof[ArrBar]().unaliased_typ == typeof[[]Bar]().idx

	a := Bar{}
	assert typeof(a).unaliased_typ == typeof[Foo]().idx

	b := ArrBar{}
	assert typeof(b).unaliased_typ == typeof[[]Bar]().idx
}
