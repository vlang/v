interface UnwrapAnimal {
	name string
}

struct UnwrapDog {
	name string
	bark string
}

struct UnwrapCat {
	name string
}

fn unwrap_is(a ?UnwrapAnimal) string {
	mut out := ''
	if a != none {
		if a is UnwrapDog {
			out += 'dog:${a.name}:${a.bark}'
		} else {
			out += 'not-dog:${a.name}'
		}
	}
	return out
}

fn unwrap_as(a ?UnwrapAnimal) string {
	if a != none {
		dog := a as UnwrapDog
		return dog.bark
	}
	return ''
}

fn unwrap_match(a ?UnwrapAnimal) string {
	if a != none {
		return match a {
			UnwrapDog { 'm-dog:${a.name}:${a.bark}' }
			UnwrapCat { 'm-cat:${a.name}' }
			else { 'm-other' }
		}
	}
	return 'none'
}

fn unwrap_chained(a ?UnwrapAnimal) string {
	if a != none && a is UnwrapDog && a.bark == 'woof' {
		return 'chained:${a.name}'
	}
	return ''
}

// A `?Interface` narrowed by `a != none` tests and casts the payload box, not
// the `?T` wrapper that stores it.
fn test_is_on_unwrapped_option_of_interface() {
	assert unwrap_is(UnwrapAnimal(UnwrapDog{'rex', 'woof'})) == 'dog:rex:woof'
	assert unwrap_is(UnwrapAnimal(UnwrapCat{'tom'})) == 'not-dog:tom'
	assert unwrap_is(none) == ''
}

fn test_as_on_unwrapped_option_of_interface() {
	assert unwrap_as(UnwrapAnimal(UnwrapDog{'rex', 'woof'})) == 'woof'
	assert unwrap_as(none) == ''
}

fn test_match_on_unwrapped_option_of_interface() {
	assert unwrap_match(UnwrapAnimal(UnwrapDog{'rex', 'woof'})) == 'm-dog:rex:woof'
	assert unwrap_match(UnwrapAnimal(UnwrapCat{'tom'})) == 'm-cat:tom'
	assert unwrap_match(none) == 'none'
}

fn test_chained_is_on_unwrapped_option_of_interface() {
	assert unwrap_chained(UnwrapAnimal(UnwrapDog{'rex', 'woof'})) == 'chained:rex'
	assert unwrap_chained(UnwrapAnimal(UnwrapDog{'rex', 'yip'})) == ''
	assert unwrap_chained(none) == ''
}
