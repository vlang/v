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

struct Slot {
mut:
	value &Component
}

fn (s Slot) get() &Component {
	return s.value
}

fn (s Slot) get_or_new(limit int) &Component {
	if s.value.hits < limit {
		return &Component{}
	}
	return s.value
}

fn (mut s Slot) set(value &Component) {
	s.value = unsafe { value }
}

fn (mut s Slot) acquire() &Component {
	s.value = &Component{
		hits: 1
	}
	return s.value
}

fn fill(mut slot Slot, value &Component) {
	slot.value = unsafe { value }
}

fn refreshed(mut slot Slot) &Component {
	slot = Slot{
		value: &Component{
			hits: 1
		}
	}
	return slot.value
}

fn two(value &Component) (int, &Component) {
	return 1, value
}

fn test_field_rebound_by_method_or_function() {
	old := &Component{}
	mut fresh := &Component{}
	mut by_method := Slot{
		value: old
	}
	by_method.set(fresh)
	mut a := by_method.get()
	a.hits = 1
	assert fresh.hits == 1
	mut by_function := Slot{
		value: old
	}
	fill(mut by_function, fresh)
	mut b := by_function.value
	b.hits = 2
	assert fresh.hits == 2
	assert old.hits == 0
}

fn test_field_rebound_by_assignment() {
	old := &Component{}
	mut fresh := &Component{}
	mut single := Slot{
		value: old
	}
	single.value = fresh
	mut a := single.value
	a.hits = 1
	assert fresh.hits == 1
	mut count := 0
	mut multi := Slot{
		value: old
	}
	count, multi.value = two(fresh)
	mut b := multi.get()
	b.hits += count
	assert fresh.hits == 2
	mut whole := Slot{
		value: old
	}
	whole = Slot{
		value: fresh
	}
	mut c := whole.get()
	c.hits++
	assert fresh.hits == 3
	assert old.hits == 0
}

fn test_field_rebound_later_in_loop() {
	old := &Component{}
	mut fresh := &Component{}
	mut slot := Slot{
		value: old
	}
	for i in 0 .. 3 {
		if i > 0 {
			mut current := slot.value
			current.hits++
		}
		slot.value = fresh
	}
	assert fresh.hits == 2
	assert old.hits == 0
}

fn test_field_rebound_in_closure() {
	old := &Component{}
	mut fresh := &Component{}
	mut slot := Slot{
		value: old
	}
	f := fn [mut slot, mut fresh] () {
		slot.value = fresh
		mut current := slot.value
		current.hits = 3
	}
	f()
	assert old.hits == 0
}

fn test_field_rebound_in_callee() {
	old := &Component{}
	mut slot := Slot{
		value: old
	}
	mut a := slot.acquire()
	a.hits = 7
	assert slot.value.hits == 7
	mut second := Slot{
		value: old
	}
	mut b := refreshed(mut second)
	b.hits = 8
	assert second.value.hits == 8
	assert old.hits == 0
}

fn test_callee_returns_fresh_storage_on_some_path() {
	old := &Component{}
	slot := Slot{
		value: old
	}
	mut a := slot.get_or_new(5)
	a.hits = 7
	assert old.hits == 0
}

fn test_same_name_in_other_scopes() {
	old := &Component{}
	mut fresh := &Component{}
	if fresh.hits == 0 {
		slot := Slot{
			value: old
		}
		assert slot.value.hits == 0
	}
	for slot in [Slot{ value: fresh }] {
		mut current := slot.value
		current.hits = 4
	}
	assert fresh.hits == 4
	box := Slot{
		value: old
	}
	f := fn (box Slot) {
		mut current := box.value
		current.hits = 5
	}
	f(Slot{ value: fresh })
	assert fresh.hits == 5
	assert box.value.hits == 0
}

struct Wrapper {
mut:
	component Component
}

fn test_address_of_field_in_mutable_storage() {
	initial := Component{
		hits: 1
	}
	mut wrapper := Wrapper{
		component: initial
	}
	slot := Slot{
		value: &wrapper.component
	}
	mut a := slot.value
	a.hits = 7
	assert wrapper.component.hits == 7
	// The pointer binding is immutable, the storage behind it is not.
	view := &wrapper
	second := Slot{
		value: &view.component
	}
	mut b := second.get()
	b.hits = 8
	assert wrapper.component.hits == 8
	assert initial.hits == 1
}

fn test_immutable_binding_of_mutable_pointer() {
	mut fresh := &Component{}
	same := fresh
	slot := Slot{
		value: same
	}
	mut a := slot.value
	a.hits = 2
	assert fresh.hits == 2
}

fn test_alias_rebound_to_fresh_storage() {
	old := &Component{}
	slot := Slot{
		value: old
	}
	mut a := slot.get()
	a = &Component{}
	a.hits = 6
	assert a.hits == 6
	assert old.hits == 0
}

fn (s &Slot) set_by_reference(value &Component) {
	unsafe {
		s.value = value
	}
}

fn (s &Slot) set_through_copy(value &Component) {
	copy := unsafe { s }
	unsafe {
		copy.value = value
	}
}

fn (s &Slot) set_indirectly(value &Component) {
	s.set_by_reference(value)
}

fn fill_by_reference(slot &Slot, value &Component) {
	unsafe {
		slot.value = value
	}
}

fn apply(f fn (&Component), value &Component) {
	f(value)
}

fn test_field_rebound_by_method_value() {
	old := &Component{}
	mut fresh := &Component{}
	mut called := Slot{
		value: old
	}
	f := called.set
	f(fresh)
	mut a := called.value
	a.hits = 1
	assert called.value.hits == 1
	mut passed := Slot{
		value: old
	}
	apply(passed.set, fresh)
	mut b := passed.get()
	b.hits = 2
	assert passed.value.hits == 2
	assert old.hits == 0
}

fn test_field_rebound_through_reference() {
	old := &Component{}
	mut fresh := &Component{}
	mut first := Slot{
		value: old
	}
	first.set_by_reference(fresh)
	mut a := first.value
	a.hits = 1
	assert fresh.hits == 1
	mut second := Slot{
		value: old
	}
	second.set_through_copy(fresh)
	mut b := second.value
	b.hits = 2
	assert fresh.hits == 2
	mut third := Slot{
		value: old
	}
	third.set_indirectly(fresh)
	mut c := third.value
	c.hits = 3
	assert fresh.hits == 3
	mut fourth := Slot{
		value: old
	}
	fill_by_reference(fourth, fresh)
	mut d := fourth.value
	d.hits = 4
	assert fresh.hits == 4
	assert old.hits == 0
}
