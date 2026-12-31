// A branch for several types is copied for each type. A type check of the same variable in the
// branch reads the variable again, and not a part of the outer type.
struct Cat {
	name string
}

struct Dog {
	name string
}

struct Fish {
	size int
}

type Animal = Cat | Dog | Fish
type Pet = Cat | Dog
type Thing = Pet | string

interface Named {
	name string
}

fn match_with_else(animal Animal) string {
	match animal {
		Cat, Dog {
			return match animal {
				Cat { 'cat ${animal.name}' }
				else { 'other' }
			}
		}
		Fish {
			return 'fish ${animal.size}'
		}
	}
}

fn match_all_types(animal Animal) string {
	return match animal {
		Cat, Dog {
			kind := match animal {
				Cat { 'cat ' + animal.name }
				Dog { 'dog ' + animal.name }
				else { '' }
			}
			kind + ' ' + animal.name
		}
		Fish {
			'fish'
		}
	}
}

fn if_is(animal Animal) string {
	match animal {
		Cat, Dog {
			if animal is Dog {
				return 'dog ' + animal.name
			}
			return 'not a dog ' + animal.name
		}
		else {
			return 'else'
		}
	}
}

fn same_types(animal Animal) string {
	match animal {
		Cat, Dog {
			match animal {
				Cat, Dog { return animal.name }
				else { return 'none' }
			}
		}
		Fish {
			return ''
		}
	}
}

fn sum_in_sum(thing Thing) string {
	return match thing {
		Pet {
			match thing {
				Cat { 'cat ' + thing.name }
				Dog { 'dog ' + thing.name }
			}
		}
		string {
			thing
		}
	}
}

fn interface_value(named Named) string {
	match named {
		Cat, Dog {
			if named is Cat {
				return 'cat ' + named.name
			}
			return 'not a cat ' + named.name
		}
		else {
			return named.name
		}
	}
}

fn test_sum_type() {
	cat := Animal(Cat{'tom'})
	dog := Animal(Dog{'rex'})
	fish := Animal(Fish{3})
	assert [cat, dog, fish].map(match_with_else(it)) == ['cat tom', 'other', 'fish 3']
	assert [cat, dog, fish].map(match_all_types(it)) == ['cat tom tom', 'dog rex rex', 'fish']
	assert [cat, dog, fish].map(if_is(it)) == ['not a dog tom', 'dog rex', 'else']
	assert [cat, dog, fish].map(same_types(it)) == ['tom', 'rex', '']
}

fn test_sum_type_in_a_sum_type() {
	assert sum_in_sum(Thing(Pet(Cat{'tom'}))) == 'cat tom'
	assert sum_in_sum(Thing(Pet(Dog{'rex'}))) == 'dog rex'
	assert sum_in_sum(Thing('text')) == 'text'
}

fn test_interface() {
	assert interface_value(Named(Cat{'tom'})) == 'cat tom'
	assert interface_value(Named(Dog{'rex'})) == 'not a cat rex'
}
