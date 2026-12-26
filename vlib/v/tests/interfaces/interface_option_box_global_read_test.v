// vtest vflags: -enable-globals
// A field read through an interface must see the object it boxes when the object
// reached `?Interface` from a global of type `?&T`, also in a function placed before
// the one that boxes it.
interface Named {
	name string
}

@[heap]
struct GlobalConc {
mut:
	name string
}

struct Holder {
mut:
	slot ?Named
}

__global g_conc = ?&GlobalConc(none)

fn read_before_the_box(h Holder) string {
	slot := h.slot or { return 'none' }
	return slot.name
}

fn box_from_a_global() Holder {
	mut h := Holder{}
	h.slot = g_conc
	return h
}

fn test_a_field_read_sees_a_change_made_after_a_global_option_box() {
	mut c := &GlobalConc{
		name: 'old'
	}
	g_conc = ?&GlobalConc(c)
	h := box_from_a_global()
	c.name = 'new'
	assert read_before_the_box(h) == 'new'
}
