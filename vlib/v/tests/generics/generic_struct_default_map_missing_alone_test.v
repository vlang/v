struct Box[T] {
	value T
}

struct Item {
	size int = Box{
		value: 300
	}.value
}

struct MutBox[T] {
	value T
}

struct MutItem {
mut:
	size int = MutBox{
		value: 300
	}.value
}

type MyItem = Item
type Inner = [2]Item
type M = map[string]Item

struct Holder {
	m map[string]Item
}

fn get_map() map[string]Item {
	return map[string]Item{}
}

fn test_generic_struct_default_for_missing_map_key_alone() {
	items := map[string]Item{}
	assert items['a'].size == 300
	fixed := map[string][2]Item{}
	assert fixed['a'][0].size == 300
	assert fixed['a'][1].size == 300
	matrix := map[string][2][2]Item{}
	assert matrix['a'][1][1].size == 300
	aliased_fixed := map[string][2]MyItem{}
	assert aliased_fixed['a'][0].size == 300
	inner_map := map[string]Inner{}
	assert inner_map['a'][0].size == 300
	aliased_map := M{}
	assert aliased_map['a'].size == 300
	mut writable := map[string]MutItem{}
	writable['a'].size = 5
	assert writable['a'].size == 5
	holder := Holder{}
	assert holder.m['a'].size == 300
	assert get_map()['a'].size == 300
}
