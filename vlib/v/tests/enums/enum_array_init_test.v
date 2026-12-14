enum Enum {
	thing = 10
}

fn test_enum_array_init() {
	x := []Enum{len: 10, init: .thing}
	assert x[0] == .thing
	assert x.all(it == .thing)
}

struct Abc {
mut:
	flags []Flag
}

enum Flag {
	flag_one
	flag_two
}

fn test_enum_array_field() {
	mut a := Abc{}
	a.flags << .flag_one
	assert true
	a.flags << .flag_two
	assert true
	a.flags << .flag_one
	println(a)
	assert true
}

enum Animal {
	cat
	cow
	dog
	eagle
	horse
	rabbit
	snake
}

fn test_enum_shorthand_in_maps_and_arrays() {
	map_1 := {
		Animal.cat: 'gato'
		.dog:       'perro'
		.rabbit:    'conejo'
	}
	assert map_1.str() == "{cat: 'gato', dog: 'perro', rabbit: 'conejo'}"
	map_2 := {
		'gato':   Animal.cat
		'perro':  .dog
		'conejo': .rabbit
	}
	assert map_2.str() == "{'gato': cat, 'perro': dog, 'conejo': rabbit}"

	array := [Animal.cat, .dog, .rabbit]
	assert array.str() == '[cat, dog, rabbit]'
	// vfmt off
	array_1 := [Animal.cat .dog .rabbit]
	// vfmt on
	assert array_1.str() == '[cat, dog, rabbit]'
}

enum AppendMode {
	first
	second
}

struct AppendHolder {
mut:
	modes []AppendMode
}

fn test_enum_append_conditional_context() {
	mut holder := AppendHolder{}
	for yes in [true, false] {
		holder.modes << if yes { .first } else { .second }
		holder.modes << (match yes {
			true { .first }
			false { .second }
		})
		holder.modes << if yes {
			value := AppendMode.first
			value
		} else {
			.second
		}
	}
	assert holder.modes == [.first, .first, .first, .second, .second, .second]
}
