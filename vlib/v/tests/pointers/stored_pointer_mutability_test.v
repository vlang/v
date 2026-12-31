@[heap]
struct Component {
mut:
	hits int
}

struct Holder[T] {
	value T
}

fn (h Holder[T]) get() T {
	return h.value
}

fn test_mutable_origin_through_stored_pointer_field() {
	mut component := Component{
		hits: 1
	}
	h := Holder[&Component]{
		value: &component
	}
	mut alias := h.get()
	alias.hits = 7
	assert component.hits == 7
}

fn test_mutable_origin_through_field_read() {
	mut component := Component{
		hits: 2
	}
	h := Holder[&Component]{
		value: &component
	}
	mut alias := h.value
	alias.hits = 9
	assert component.hits == 9
}

fn test_fresh_heap_storage_through_stored_pointer_field() {
	h := Holder[&Component]{
		value: &Component{
			hits: 3
		}
	}
	mut alias := h.get()
	alias.hits = 5
	assert h.value.hits == 5
}
