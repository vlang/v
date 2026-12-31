// vtest vflags: -autofree -gc none
struct Text {
mut:
	s string
}

fn (t Text) clone() Text {
	return Text{t.s.clone()}
}

// free makes a second free of the same value fail.
fn (mut t Text) free() {
	unsafe {
		assert t.s.str[0] != `-`
		for i in 0 .. t.s.len {
			t.s.str[i] = `-`
		}
		C.free(t.s.str)
	}
}

fn text(c string, n int) Text {
	return Text{c.repeat(n)}
}

@[heap]
struct Slot {
mut:
	text Text
}

fn (mut slot Slot) free() {
	unsafe { slot.text.free() }
}

// slot.free() already freed the text, so the assignment must not free it again.
fn test_assign_field_after_free_by_reference() {
	mut slot := &Slot{text('a', 4)}
	unsafe { slot.free() }
	slot.text = text('n', 4)
	assert slot.text.s == 'nnnn'
}
