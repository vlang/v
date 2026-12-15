import json2

type Props = map[string]int
type MyInt = int
type Ids = []int

struct AliasFields {
	by_name  map[string]Props
	opt_map  ?Props
	opt_nest ?map[string]Props
	opt_int  ?MyInt
	opt_ids  ?Ids
}

// A map whose values are a map alias was decoded to an empty map, and an option
// of a map alias crashed.
fn test_map_alias_values() {
	top := json2.decode[map[string]Props]('{"a":{"x":1,"y":2},"b":{}}')!
	assert top['a'] == Props({
		'x': 1
		'y': 2
	})
	assert top['b'].len == 0

	fields := json2.decode[AliasFields]('{"by_name":{"n":{"k":1}},"opt_map":{"z":5},"opt_nest":{"p":{"q":3}},"opt_int":7,"opt_ids":[1,2]}')!
	assert fields.by_name['n']['k'] == 1
	opt_map := (fields.opt_map or { panic('opt_map should be set') }).clone()
	assert opt_map['z'] == 5
	opt_nest := (fields.opt_nest or { panic('opt_nest should be set') }).clone()
	assert opt_nest['p']['q'] == 3
	assert fields.opt_int? == MyInt(7)
	opt_ids := fields.opt_ids or { panic('opt_ids should be set') }
	assert opt_ids == Ids([1, 2])
}

// A string, number or boolean decodes into the plain variant rather than an alias
// of the same type, like in the removed `json` module.
type MyString = string
type MyBool = bool
type StrSum = MyString | int | string
type NumSum = MyInt | int
type BoolSum = MyBool | bool
type OnlyAlias = MyString | int

fn test_plain_variant_wins_over_alias() {
	s := json2.decode[StrSum]('"foo"')!
	assert s.type_name() == 'string'
	n := json2.decode[NumSum]('3')!
	assert n.type_name() == 'int'
	b := json2.decode[BoolSum]('true')!
	assert b.type_name() == 'bool'
	a := json2.decode[OnlyAlias]('"x"')!
	assert a.type_name() == 'MyString'
	num := json2.decode[OnlyAlias]('5')!
	assert num.type_name() == 'int'
}

struct Holder {
	field StrSum
}

fn test_struct_field_plain_variant_wins_over_alias() {
	h := json2.decode[Holder]('{"field":"foo"}')!
	assert h.field.type_name() == 'string'
	assert h.field == StrSum('foo')
}

struct MultiPointerBase {
	d &&int
}

// The embedded struct is decoded by a separate path from plain struct fields.
struct MultiPointerFields {
	MultiPointerBase
	e ?&&&string
	n &&int
	m ?&&int
}

fn test_multi_pointer_fields() {
	decoded := json2.decode[MultiPointerFields]('{"d": 7, "e": "x", "n": null, "m": null}')!
	assert **decoded.d == 7
	e := decoded.e or { panic('e should be set') }
	assert ***e == 'x'
	assert decoded.n == unsafe { nil }
	assert decoded.m == none
}

struct MultiPointerElem {
	value int = 7
}

struct MultiPointerContainers {
	list   []&&int
	fixed  [2]&&string
	by_key map[string]&&MultiPointerElem
	triple []&&&int
	opts   []?&&int
}

fn test_multi_pointer_container_elements() {
	decoded := json2.decode[MultiPointerContainers]('{"list":[1,null,2],"fixed":["a","b"],"by_key":{"k":{"value":3}},"triple":[9],"opts":[5,null]}')!
	assert decoded.list.len == 3
	assert **decoded.list[0] == 1
	assert **decoded.list[2] == 2
	assert **decoded.fixed[0] == 'a'
	assert **decoded.fixed[1] == 'b'
	elem := decoded.by_key['k'] or { panic('k should be set') }
	assert (**elem).value == 3
	assert ***decoded.triple[0] == 9
	first := decoded.opts[0] or { panic('the first option should be set') }
	assert **first == 5
	assert decoded.opts[1] == none
	top := json2.decode[[]&&int]('[3]')!
	assert **top[0] == 3
}

struct DeepPointers {
	value &&&&int
	opt   ?&&&&&string
	list  []&&&&int
	by_id map[string]&&&&int
}

fn test_pointers_of_any_depth() {
	assert ****json2.decode[&&&&int]('5')! == 5
	deep := json2.decode[DeepPointers]('{"value":1,"opt":"x","list":[2],"by_id":{"k":3}}')!
	assert ****deep.value == 1
	opt := deep.opt or { panic('opt should be set') }
	assert *****opt == 'x'
	assert ****deep.list[0] == 2
	by_id := deep.by_id['k'] or { panic('k should be set') }
	assert ****by_id == 3
}

struct StringArrayInner {
	inner  string
	deeper []string
}

struct StringArrayDefaultInner {
	deeper []string
	count  int = 7
}

struct StringArrayDefaultOuter {
	inner &StringArrayDefaultInner = unsafe { nil }
}

struct StringArrayPointerOuter {
	inner &StringArrayInner = unsafe { nil }
}

struct StringArrayValueOuter {
	inner StringArrayInner
}

fn test_decode_string_array_through_struct_pointer() {
	document := '{"inner":{"inner":"x","deeper":["a","b","escaped\\nvalue",""]}}'
	pointer := json2.decode[StringArrayPointerOuter](document)!
	value := json2.decode[StringArrayValueOuter](document)!
	assert pointer.inner.inner == 'x'
	assert pointer.inner.deeper == ['a', 'b', 'escaped\nvalue', '']
	assert pointer.inner.deeper == value.inner.deeper
	assert json2.encode(pointer) == document
}

fn test_decode_string_array_through_top_level_and_array_pointers() {
	inner := json2.decode[&StringArrayInner]('{"deeper":["a","b"]}')!
	assert inner.deeper == ['a', 'b']
	values := json2.decode[[]&StringArrayInner]('[{"deeper":["x"]},{"deeper":["y","z"]}]')!
	assert values[0].deeper == ['x']
	assert values[1].deeper == ['y', 'z']
	array := json2.decode[&[]string]('["a","b"]')!
	assert *array == ['a', 'b']
}

fn test_decode_pointer_struct_retains_field_defaults() {
	value := json2.decode[StringArrayDefaultOuter]('{"inner":{"deeper":["a"]}}')!
	assert value.inner.deeper == ['a']
	assert value.inner.count == 7
}
