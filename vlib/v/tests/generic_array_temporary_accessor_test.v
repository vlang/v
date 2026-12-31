struct User {
	name string
}

struct Page {
	owner User
}

struct Slot[T] {
	value T
}

fn test_temporary_array_accessors_with_generic_instance() {
	ports := {
		'http': 80
	}
	port := ports.values().first()
	assert port == 80
	assert ports.keys().last() == 'http'
	users := {
		'a': User{'Ann'}
	}
	page := Page{ owner: users.values().first() }
	assert page.owner.name == 'Ann'
	list := [1, 2]
	assert list.clone().first() == 1
	assert list.clone().last() == 2
	assert Slot[int]{1}.value == 1
}
