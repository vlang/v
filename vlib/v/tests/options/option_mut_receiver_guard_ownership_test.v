// vtest vflags: -d ownership -gc none

struct GuardPayload {
	name string
}

struct GuardHolder {
mut:
	name ?string
	data ?[]u8
	item ?GuardPayload
}

fn (mut h GuardHolder) has_name() bool {
	mut found := false
	if name := h.name {
		found = name.len > 0
	}
	return found
}

fn has_guard_payload(mut h GuardHolder) bool {
	mut found := false
	if item := h.item {
		found = item.name == 'payload'
	}
	return found
}

fn read_guard_array(mut h GuardHolder) int {
	return if data := h.data { data.len } else { 0 }
}

fn change_guard_array_copy(mut h GuardHolder) {
	if data := h.data {
		mut copied := data.clone()
		copied[0] = 99
		assert copied[0] == 99
	}
}

fn change_guard_array(mut h GuardHolder) {
	if mut data := h.data {
		data[0] = 99
		assert data[0] == 99
	}
}

fn read_guard_pointer(h &GuardHolder) bool {
	mut found := false
	if item := h.item {
		found = item.name == 'payload'
	}
	return found
}

fn test_guards_keep_mut_receiver_and_parameter_fields() {
	mut holder := GuardHolder{
		name: 'name'.clone()
		data: [u8(1), 2, 3]
		item: GuardPayload{'payload'.clone()}
	}
	for _ in 0 .. 3 {
		assert holder.has_name()
		assert has_guard_payload(mut holder)
		assert read_guard_array(mut holder) == 3
		change_guard_array_copy(mut holder)
		assert read_guard_pointer(&holder)
	}
	assert holder.name != none
	assert holder.data != none
	assert holder.item != none
	assert holder.data?[0] == 1
	// The mutable guard borrows the field through the mut parameter.
	change_guard_array(mut holder)
	assert holder.data?[0] == 99
}

fn test_guards_keep_absent_fields_absent() {
	mut holder := GuardHolder{}
	assert !holder.has_name()
	assert !has_guard_payload(mut holder)
	assert read_guard_array(mut holder) == 0
	change_guard_array_copy(mut holder)
	change_guard_array(mut holder)
	assert !read_guard_pointer(&holder)
	assert holder.name == none
	assert holder.data == none
	assert holder.item == none
}
