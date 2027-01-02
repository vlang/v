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

type MapAlias = map[string]int
type OptMapAlias = ?map[string]int
type OptArrAlias = ?[]int
type SumAlias = Abc

fn res_map_helper() !map[string]int {
	return error('empty')
}

fn opt_ptr_helper() ?&int {
	return none
}

fn res_ptr_helper() !&int {
	return error('empty')
}

fn test_typeof_option_result_and_collection_properties() {
	m := ?map[string]int(none)
	assert typeof(m).name == '?map[string]int'
	assert typeof(m).idx == typeof[?map[string]int]().idx
	assert typeof(m).payload_type == typeof[map[string]int]().idx
	assert typeof(m).payload_type.key_type == typeof[string]().idx
	assert typeof(m).payload_type.value_type == typeof[int]().idx

	assert typeof(res_map_helper()).name == '!map[string]int'
	assert typeof(res_map_helper()).idx == typeof[!map[string]int]().idx
	assert typeof(res_map_helper()).payload_type == typeof[map[string]int]().idx
	assert typeof(res_map_helper()).payload_type.key_type == typeof[string]().idx
	assert typeof(res_map_helper()).payload_type.value_type == typeof[int]().idx

	assert typeof[OptMapAlias]().payload_type == typeof[map[string]int]().idx
	assert typeof[OptMapAlias]().payload_type.key_type == typeof[string]().idx
	assert typeof[OptArrAlias]().payload_type.element_type == typeof[int]().idx

	pm := map[string]int{}
	assert typeof(pm).key_type == typeof[string]().idx
	assert typeof(pm).value_type == typeof[int]().idx
	assert typeof[MapAlias]().key_type == typeof[string]().idx
	assert typeof[MapAlias]().value_type == typeof[int]().idx

	arr := [1, 2, 3]
	farr := [3]int{}
	assert typeof(arr).element_type == typeof[int]().idx
	assert typeof(farr).element_type == typeof[int]().idx

	v := 42
	ptr := &v
	assert typeof(ptr).pointee_type == typeof[int]().idx
	assert typeof(opt_ptr_helper()).pointee_type == typeof[int]().idx
	assert typeof(res_ptr_helper()).pointee_type == typeof[int]().idx
	assert typeof(opt_ptr_helper()).payload_type.pointee_type == typeof[int]().idx

	assert typeof[Abc]().variant_types == [typeof[int]().idx, typeof[string]().idx]
	assert typeof[SumAlias]().variant_types == [typeof[int]().idx, typeof[string]().idx]

	m2 := ?map[string]int({
		'a': 1
	})
	if m2 != none {
		assert typeof(m2).key_type == typeof[string]().idx
		assert typeof(m2).value_type == typeof[int]().idx
	}

	z1 := $zero(typeof(m).payload_type)
	z2 := typeof(m).payload_type{}
	z3 := typeof(m).payload_type.key_type{}
	assert z1.len == 0
	assert z2.len == 0
	assert z3 == ''
}

struct TypeofFieldStruct {
	m ?map[string]int
	p map[string]int
}

fn check_mut_ptr_typeof(mut p &int) {
	assert typeof(p).pointee_type == typeof[int]().idx
	assert typeof(p).idx == typeof[&int]().idx
}

fn check_mut_double_ptr_typeof(mut pp &&int) {
	assert typeof(pp).pointee_type == typeof[&int]().idx
	assert typeof(pp).pointee_type.pointee_type == typeof[int]().idx
}

fn inspect_guarded_fields[T](x T) []int {
	mut idxs := []int{}
	$for f in T.fields {
		$if f.typ is $map {
			idxs << typeof(x.$(f.name)).key_type
		} $else $if f.typ is $option {
			idxs << typeof(x.$(f.name)).payload_type
		}
	}
	return idxs
}

fn generic_map_key_type[T]() int {
	return T.key_type
}

fn test_typeof_mut_ptr_and_guarded_comptime_fields() {
	mut val := 1
	mut p := &val
	mut pp := &p
	check_mut_ptr_typeof(mut p)
	check_mut_double_ptr_typeof(mut pp)

	s := TypeofFieldStruct{}
	mut direct_idxs := []int{}
	$for f in TypeofFieldStruct.fields {
		$if f.typ is $map {
			direct_idxs << typeof(s.$(f.name)).key_type
		} $else $if f.typ is $option {
			direct_idxs << typeof(s.$(f.name)).payload_type
		}
	}
	assert direct_idxs == [typeof[map[string]int]().idx, typeof[string]().idx]
	assert inspect_guarded_fields(s) == [typeof[map[string]int]().idx, typeof[string]().idx]
	assert generic_map_key_type[map[string]int]() == typeof[string]().idx
}
