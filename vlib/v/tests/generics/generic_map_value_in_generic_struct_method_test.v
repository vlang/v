struct Wrapped[T] {
	value T
}

struct WrappedStore[T] {
mut:
	data map[string]Wrapped[T]
}

fn new_wrapped_store[T]() WrappedStore[T] {
	return WrappedStore[T]{
		data: map[string]Wrapped[T]{}
	}
}

fn new_seeded_wrapped_store[T](key string, val T) WrappedStore[T] {
	return WrappedStore[T]{
		data: {
			key: Wrapped[T]{
				value: val
			}
		}
	}
}

fn (mut store WrappedStore[T]) set(key string, val T) {
	store.data[key] = Wrapped[T]{
		value: val
	}
}

fn (mut store WrappedStore[T]) get(key string) !T {
	if record := store.data[key] {
		return record.value
	}
	return error('missing')
}

struct DirectStore[T] {
mut:
	data map[string]T
}

fn new_direct_store[T]() DirectStore[T] {
	return DirectStore[T]{
		data: map[string]T{}
	}
}

fn new_seeded_direct_store[T](key string, val T) DirectStore[T] {
	return DirectStore[T]{
		data: {
			key: val
		}
	}
}

fn (mut store DirectStore[T]) set(key string, val T) {
	store.data[key] = val
}

fn (mut store DirectStore[T]) get(key string) !T {
	if record := store.data[key] {
		return record
	}
	return error('missing')
}

struct IntKeyWrappedStore[T] {
mut:
	data map[int]Wrapped[T]
}

fn new_int_key_wrapped_store[T]() IntKeyWrappedStore[T] {
	return IntKeyWrappedStore[T]{
		data: map[int]Wrapped[T]{}
	}
}

fn new_seeded_int_key_wrapped_store[T](key int, val T) IntKeyWrappedStore[T] {
	return IntKeyWrappedStore[T]{
		data: {
			key: Wrapped[T]{
				value: val
			}
		}
	}
}

fn (mut store IntKeyWrappedStore[T]) set(key int, val T) {
	store.data[key] = Wrapped[T]{
		value: val
	}
}

fn (mut store IntKeyWrappedStore[T]) get(key int) !T {
	if record := store.data[key] {
		return record.value
	}
	return error('missing')
}

struct IntKeyDirectStore[T] {
mut:
	data map[int]T
}

fn new_int_key_direct_store[T]() IntKeyDirectStore[T] {
	return IntKeyDirectStore[T]{
		data: map[int]T{}
	}
}

fn new_seeded_int_key_direct_store[T](key int, val T) IntKeyDirectStore[T] {
	return IntKeyDirectStore[T]{
		data: {
			key: val
		}
	}
}

fn (mut store IntKeyDirectStore[T]) set(key int, val T) {
	store.data[key] = val
}

fn (mut store IntKeyDirectStore[T]) get(key int) !T {
	if record := store.data[key] {
		return record
	}
	return error('missing')
}

struct UserRecord {
	name string
}

fn test_generic_struct_method_with_generic_map_value() {
	mut string_store := new_wrapped_store[string]()
	string_store.set('alpha', 'one')
	assert string_store.get('alpha')! == 'one'

	mut record_store := new_wrapped_store[UserRecord]()
	record_store.set('alpha', UserRecord{
		name: 'two'
	})
	assert record_store.get('alpha')!.name == 'two'

	mut seeded_string_store := new_seeded_wrapped_store('seed', 'three')
	assert seeded_string_store.get('seed')! == 'three'

	mut seeded_record_store := new_seeded_wrapped_store('seed', UserRecord{
		name: 'four'
	})
	assert seeded_record_store.get('seed')!.name == 'four'
}

fn test_generic_struct_method_with_int_key_generic_map_value() {
	mut string_store := new_int_key_wrapped_store[string]()
	string_store.set(1, 'one')
	assert string_store.get(1)! == 'one'

	mut record_store := new_int_key_wrapped_store[UserRecord]()
	record_store.set(1, UserRecord{
		name: 'two'
	})
	assert record_store.get(1)!.name == 'two'

	mut seeded_string_store := new_seeded_int_key_wrapped_store(2, 'three')
	assert seeded_string_store.get(2)! == 'three'

	mut seeded_record_store := new_seeded_int_key_wrapped_store(2, UserRecord{
		name: 'four'
	})
	assert seeded_record_store.get(2)!.name == 'four'
}

fn test_generic_struct_method_with_int_key_direct_generic_map_value() {
	mut string_store := new_int_key_direct_store[string]()
	string_store.set(1, 'one')
	assert string_store.get(1)! == 'one'

	mut record_store := new_int_key_direct_store[UserRecord]()
	record_store.set(1, UserRecord{
		name: 'two'
	})
	assert record_store.get(1)!.name == 'two'

	mut seeded_string_store := new_seeded_int_key_direct_store(2, 'three')
	assert seeded_string_store.get(2)! == 'three'

	mut seeded_record_store := new_seeded_int_key_direct_store(2, UserRecord{
		name: 'four'
	})
	assert seeded_record_store.get(2)!.name == 'four'
}

fn test_generic_struct_method_with_direct_generic_map_value() {
	mut string_store := new_direct_store[string]()
	string_store.set('alpha', 'one')
	assert string_store.get('alpha')! == 'one'

	mut record_store := new_direct_store[UserRecord]()
	record_store.set('alpha', UserRecord{
		name: 'two'
	})
	assert record_store.get('alpha')!.name == 'two'

	mut seeded_string_store := new_seeded_direct_store('seed', 'three')
	assert seeded_string_store.get('seed')! == 'three'

	mut seeded_record_store := new_seeded_direct_store('seed', UserRecord{
		name: 'four'
	})
	assert seeded_record_store.get('seed')!.name == 'four'
}

struct Entity {
	id u16
}

struct Position {
	x f64
	y f64
	z f64
}

struct Velocity {
	x f64
	y f64
	z f64
}

interface ComponentStore[T] {
	len() int
mut:
	add(Entity, T)
}

struct Store[T] {
mut:
	items []T
}

fn (mut s Store[T]) add(_ Entity, value T) {
	s.items << value
}

fn (s &Store[T]) len() int {
	return s.items.len
}

@[heap]
struct Registry {
mut:
	data map[string]ComponentStore
}

fn new_registry() &Registry {
	return &Registry{
		data: map[string]ComponentStore{}
	}
}

fn (mut r Registry) create_store[T]() {
	if T.name in r.data {
		return
	}
	r.data[T.name] = Store[T]{}
}

fn (mut r Registry) add_component[T](entity Entity, component T) {
	r.create_store[T]()
	r.data[T.name].add(entity, component)
}

fn (mut r Registry) count[T]() int {
	return r.data[T.name].len()
}

fn test_generic_interface_map_values_can_store_multiple_concrete_instantiations() {
	mut registry := new_registry()
	entity := Entity{
		id: 1
	}
	registry.add_component(entity, Position{
		x: 10
		y: 2
		z: 0
	})
	registry.add_component(entity, Position{
		x: 11
		y: 3
		z: 1
	})
	registry.add_component(entity, Velocity{
		x: 1
		y: 2
		z: 3
	})
	assert registry.count[Position]() == 2
	assert registry.count[Velocity]() == 1
}

pub struct Set[T] {
mut:
	elements map[T]u8
}

pub fn (l Set[T]) == (r Set[T]) bool {
	if l.elements.len != r.elements.len {
		return false
	}
	for key, l_val in l.elements {
		r_val := r.elements[key] or { return false }
		if l_val != r_val {
			return false
		}
	}
	return true
}

fn test_generic_set_instantiates_map_index() {
	_ := Set[int]{}
}
