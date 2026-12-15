module main

interface Animal {
	say(message string) ?
}

struct Cat {
	name string
}

struct Dog {
	name string
}

pub fn (cat Cat) say(message string) ? {
	println('${message}, meow')
}

pub fn (dog Dog) say(message string) ? {
	println('${message}, wooff')
}

fn test_map_assign_array_of_interface() {
	mut owner_and_animals := map[string][]Animal{}

	owner_and_animals = {
		'John Doe': [
			Cat{
				name: 'Bobby'
			},
			Dog{
				name: 'Hulk'
			},
		]
	}
	println(owner_and_animals)
	assert owner_and_animals['John Doe'].len == 2
	println(owner_and_animals['John Doe'][0])
	assert '${owner_and_animals['John Doe'][0]}'.contains("name: 'Bobby'")
	println(owner_and_animals['John Doe'][1])
	assert '${owner_and_animals['John Doe'][1]}'.contains("name: 'Hulk'")
}

interface Widget {}

struct Rectangle {}

struct Children {
mut:
	children map[string]Widget
}

fn rectangle() &Rectangle {
	return &Rectangle{}
}

fn test_map_of_interfaces_infers_interface_casts_of_the_map_values() {
	rect := rectangle()
	mut m := map[string]Widget{}
	m = {
		'abc': rect
		'def': rectangle()
	}
	res := m.str()
	assert res == "{'abc': Widget(Rectangle{}), 'def': Widget(Rectangle{})}"
}

fn test_map_of_interfaces_infers_casts_of_the_map_values_when_assigned_to_a_struct_field_too() {
	mut all := &Children{}
	rect := rectangle()
	all.children = {
		'abc': rect
		'def': rectangle()
	}
	res := all.children.str()
	assert res == "{'abc': Widget(Rectangle{}), 'def': Widget(Rectangle{})}"
}
