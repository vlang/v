// Regression for https://github.com/vlang/v/issues/37562: a value whose declared type is an
// alias with its own methods must be boxed as the alias when it is not a plain variable.
interface Speaker {
	speak() string
}

struct Dog {
	name string
}

type Pet = Dog

fn (p Pet) speak() string {
	return 'pet ${p.name}'
}

type Named = string

fn (n Named) speak() string {
	return 'named ${string(n)}'
}

type Ages = map[string]int

fn (a Ages) speak() string {
	return 'ages ${a.len}'
}

struct Box[T] {
	value T
}

fn (b Box[T]) speak() string {
	return 'box ${b.value}'
}

type IntBox = Box[int]

struct Crate[T] {
	value T
}

type IntCrate = Crate[int]

fn (c IntCrate) speak() string {
	return 'crate ${c.value}'
}

struct Owner {
	pet Pet
}

fn (o Owner) get() Pet {
	return o.pet
}

struct Room {
	guest Speaker
}

fn make_pet() Pet {
	return Pet(Dog{
		name: 'rex'
	})
}

fn make_pet_ref() &Pet {
	return &Pet{
		name: 'ref'
	}
}

fn make_named() Named {
	return Named('ann')
}

fn make_ages() Ages {
	return Ages({
		'ann': 3
	})
}

fn make_int_box() IntBox {
	return IntBox(Box[int]{
		value: 1
	})
}

fn make_int_crate() IntCrate {
	return IntCrate(Crate[int]{
		value: 2
	})
}

fn try_pet(ok bool) !Pet {
	if !ok {
		return error('no pet')
	}
	return make_pet()
}

fn say(s Speaker) string {
	return s.speak()
}

fn say_all(all ...Speaker) string {
	return all.map(it.speak()).join(', ')
}

fn as_speaker() Speaker {
	return make_pet()
}

fn test_alias_call_result_as_interface_argument() {
	assert say(make_pet()) == 'pet rex'
	assert say(make_pet_ref()) == 'pet ref'
	assert say(make_named()) == 'named ann'
	assert say(make_ages()) == 'ages 1'
	assert say_all(make_pet(), make_named()) == 'pet rex, named ann'
}

fn test_generic_alias_call_result_as_interface_argument() {
	assert say(make_int_box()) == 'box 1'
	assert say(make_int_crate()) == 'crate 2'
}

fn test_alias_result_and_option_call_as_interface_argument() {
	assert say(try_pet(true)!) == 'pet rex'
	assert say(try_pet(false) or { make_pet() }) == 'pet rex'
}

fn test_alias_method_call_field_and_element_as_interface_argument() {
	owner := Owner{
		pet: Pet{
			name: 'max'
		}
	}
	pets := [make_pet()]
	by_id := {
		1: make_pet()
	}
	assert say(owner.get()) == 'pet max'
	assert say(owner.pet) == 'pet max'
	assert say(pets[0]) == 'pet rex'
	assert say(pets.first()) == 'pet rex'
	assert say(by_id[1]) == 'pet rex'
}

fn test_alias_call_result_in_other_interface_contexts() {
	speakers := [Speaker(make_pet()), make_named()]
	assert speakers.map(it.speak()) == ['pet rex', 'named ann']
	assert Room{
		guest: make_pet()
	}.guest.speak() == 'pet rex'
	assert as_speaker().speak() == 'pet rex'
}

fn test_alias_call_result_keeps_the_alias_identity() {
	direct := Speaker(make_pet())
	pet := make_pet()
	from_local := Speaker(pet)
	assert direct.type_name() == from_local.type_name()
	assert direct is Pet
	assert from_local is Pet
}
