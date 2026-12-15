struct Foo {
	x int
}

fn test_option_cast_eq_none() {
	assert ?int(none) == none
	assert !(?int(123) == none)
	assert ?int(123) != none

	assert ?string(none) == none
	assert ?string('hi') != none

	assert ?Foo(none) == none
	assert ?Foo(Foo{
		x: 1
	}) != none
}

enum A_ {
	b
}

fn test_optional_enum_compare_none() {
	mut a := ?A_(none)
	a = .b
	b := ?A_(none)
	match true {
		a == ?A_(.b) && a != b {
			assert true
		}
		else {
			assert false
		}
	}
}

struct MyStruct {
	field int
}

pub type MyOpt = ?MyStruct

fn empty() map[string]MyOpt {
	return {}
}

fn test_map_equality_with_none_alias() {
	expected := {
		'key': ?MyOpt(none)
	}
	assert dump(expected) == {
		'key': ?MyOpt(none)
	}
}
