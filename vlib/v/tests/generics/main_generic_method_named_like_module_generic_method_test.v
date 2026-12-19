import datatypes

// `main.Set[int].add` and `datatypes.Set[int].add` are both specialized as
// `Set_int__add`. The module's specialization used to register that bare name too,
// so `main`'s took its receiver type: a `datatypes__Set_int*` without `field`.
struct Set[T] {
mut:
	field []T
}

fn (mut s Set[T]) add(value T) bool {
	if value !in s.field {
		s.field << value
		return true
	}
	return false
}

fn (mut s Set[T]) remove(value T) bool {
	if value in s.field {
		s.field.delete(s.field.index(value))
		return true
	}
	return false
}

fn test_main_and_module_generic_methods_of_one_name_keep_their_own_receivers() {
	mut own := Set[int]{}
	assert own.add(3)
	assert !own.add(3)
	assert own.remove(3)
	assert own.field.len == 0
	mut other := datatypes.Set[int]{}
	other.add(4)
	other.add(4)
	assert other.size() == 1
	mut words := Set[string]{}
	assert words.add('a')
	mut other_words := datatypes.Set[string]{}
	other_words.add('a')
	assert other_words.exists('a')
}
