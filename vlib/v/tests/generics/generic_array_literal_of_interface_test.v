interface Named {
	name() string
}

struct Dog {
	id int = 3
}

fn (d Dog) name() string {
	return 'dog ${d.id}'
}

struct Cat {
	id int = 4
}

fn (c Cat) name() string {
	return 'cat ${c.id}'
}

type Meters = f64

struct Holder[T] {
	item   T
	named  []Named            = [Dog{}]
	mixed  []Named            = [Dog{}, Cat{}]
	nested [][]Named          = [[Cat{}]]
	by_key map[string][]Named = {
		'a': [Dog{}]
	}
	make   fn () []Named = fn () []Named {
		return [Cat{}]
	}
	own    []T   = [T{}]
	floats []f64 = [1, 2]
}

fn names(items []Named) string {
	return items.map(it.name()).join(', ')
}

fn new_named[T](_ T) []Named {
	return [Dog{}]
}

fn new_mixed[T](_ T) []Named {
	return [Dog{}, Cat{}]
}

fn optional_named[T](_ T) ?[]Named {
	return [Cat{}]
}

fn passed[T](_ T) string {
	return names([Dog{}])
}

fn assigned[T](_ T) []Named {
	mut items := []Named{}
	items = [Cat{}]
	return items
}

fn list_of[T](item T) []T {
	return [item]
}

fn named_of[T](item T) []Named {
	return [item]
}

fn converted[T](value int) []T {
	return [T(value), T(value + 1)]
}

fn test_an_array_literal_in_the_default_of_a_generic_struct_keeps_its_element_type() {
	holder := Holder[int]{}
	assert names(holder.named) == 'dog 3'
	assert names(holder.mixed) == 'dog 3, cat 4'
	assert names(holder.nested[0]) == 'cat 4'
	assert names(holder.by_key['a'] or { []Named{} }) == 'dog 3'
	assert names(holder.make()) == 'cat 4'
	assert holder.own == [0]
	assert holder.floats == [1.0, 2.0]
	assert Holder[Dog]{}.own[0].name() == 'dog 3'
	assert names(Holder[string]{}.named) == 'dog 3'
}

fn test_an_array_literal_in_a_generic_function_keeps_its_element_type() {
	assert names(new_named(1)) == 'dog 3'
	assert names(new_mixed('a')) == 'dog 3, cat 4'
	assert names(optional_named(1) or { []Named{} }) == 'cat 4'
	assert passed(1) == 'dog 3'
	assert names(assigned(1)) == 'cat 4'
}

fn test_an_array_literal_of_a_type_parameter() {
	assert list_of(5) == [5]
	assert list_of('a') == ['a']
	assert list_of(Dog{})[0].id == 3
	assert list_of(Named(Cat{}))[0].name() == 'cat 4'
	assert names(named_of(Dog{})) == 'dog 3'
	assert names(named_of(Cat{})) == 'cat 4'
	assert converted[u8](1) == [u8(1), 2]
	assert converted[f64](1) == [1.0, 2.0]
	assert converted[Meters](1) == [Meters(1), 2]
}
