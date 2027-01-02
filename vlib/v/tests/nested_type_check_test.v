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

interface Entity {
	id int
}

interface NamedEntity {
	Entity
	name string
}

interface Describer {
	describe() string
}

// The common fields have different offsets, so a read of the wrong type gives a wrong value.
struct User {
	id   int
	name string
	age  int
}

struct Group {
	weight f64
	id     int
	name   string
}

struct Token {
	id int
}

fn (u User) describe() string {
	return 'user ${u.age}'
}

fn (g &Group) describe() string {
	return 'group ${g.weight}'
}

type UserAlias = User
type Item = Entity | Group | UserAlias

fn several_types_to_interface(entity Entity) string {
	match entity {
		User, Group {
			if entity is NamedEntity {
				return 'named ${entity.name} ${entity.id}'
			}
			return 'not named'
		}
		else {
			return 'else ${entity.id}'
		}
	}
}

fn one_type_to_interface(entity Entity) string {
	if entity is User {
		if entity is NamedEntity {
			return 'named ${entity.name} ${entity.id}'
		}
		return 'not named'
	}
	return 'else ${entity.id}'
}

fn type_to_interface_in_condition(entity Entity) string {
	if entity is User && entity is NamedEntity {
		return 'named ' + entity.name
	}
	return 'else ${entity.id}'
}

fn type_to_interface_to_type(entity Entity) string {
	if entity is User {
		if entity is NamedEntity {
			if entity is User {
				return '${entity.name} ${entity.age}'
			}
		}
	}
	return 'else ${entity.id}'
}

fn interface_to_type(entity Entity) string {
	if entity is NamedEntity {
		match entity {
			User { return 'user ${entity.name} ${entity.age}' }
			Group { return 'group ${entity.name} ${entity.weight}' }
			else { return 'other ' + entity.name }
		}
	}
	return 'else ${entity.id}'
}

fn interface_to_type_to_interface(entity Entity) string {
	if entity is NamedEntity {
		if entity is User {
			if entity is Describer {
				return entity.describe()
			}
		}
		return 'named ' + entity.name
	}
	return 'else ${entity.id}'
}

fn sum_type_with_interface(item Item) string {
	match item {
		UserAlias, Group {
			if item is UserAlias {
				return 'user ${item.name} ${item.age}'
			}
			return 'group ' + item.name
		}
		Entity {
			if item is Group {
				return 'unexpected group'
			}
			return 'entity ${item.id}'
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

fn test_interface_to_interface() {
	entities := [Entity(User{1, 'ann', 30}), Group{2.5, 2, 'dev'}, Token{3}]
	assert entities.map(several_types_to_interface(it)) == ['named ann 1', 'named dev 2', 'else 3']
	assert entities.map(one_type_to_interface(it)) == ['named ann 1', 'else 2', 'else 3']
	assert entities.map(type_to_interface_in_condition(it)) == ['named ann', 'else 2', 'else 3']
	assert entities.map(type_to_interface_to_type(it)) == ['ann 30', 'else 2', 'else 3']
	assert entities.map(interface_to_type(it)) == ['user ann 30', 'group dev 2.5', 'else 3']
	assert entities.map(interface_to_type_to_interface(it)) == ['user 30', 'named dev', 'else 3']
}

fn test_sum_type_with_an_interface_variant() {
	user := Item(UserAlias(User{1, 'ann', 30}))
	group := Item(Group{2.5, 2, 'dev'})
	entity := Item(Entity(Group{2.5, 2, 'dev'}))
	assert [user, group, entity].map(sum_type_with_interface(it)) == ['user ann 30', 'group dev',
		'entity 2']
}
