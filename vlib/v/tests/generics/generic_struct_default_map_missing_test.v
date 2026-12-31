struct Box[T] {
	value T
}

struct Item {
	size int = Box{
		value: 300
	}.value
}

struct Outer {
	item Item
}

struct ExplicitBox[T] {
	value T
}

struct ExplicitItem {
	size int = ExplicitBox{
		value: 300
	}.value
}

fn same[T](value T) T {
	return value
}

fn test_generic_struct_default_for_missing_map_key() {
	assert same(1) == 1
	assert Box{
		value: u8(5)
	}.value == 5
	items := map[string]Item{}
	assert items['a'].size == 300
	outers := map[string]Outer{}
	assert outers['a'].item.size == 300
	nested := map[string]map[string]Item{}
	assert nested['a']['b'].size == 300
	assert ExplicitBox{
		value: u8(7)
	}.value == 7
	assert ExplicitItem{}.size == 300
}
