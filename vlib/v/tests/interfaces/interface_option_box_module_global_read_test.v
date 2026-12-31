// vtest vflags: -enable-globals
// A field read through an interface must see the object it boxes when the object
// reached `?Interface` from a global of type `?&T` declared in another module, read
// through its module name, an import alias or a nested module, also in a function
// placed before the one that boxes it. Each way has its own concrete type, so one
// that is not recognised cannot be hidden by another that is.
import v.tests.testdata.interface_box_globals
import v.tests.testdata.interface_box_globals as boxalias
import v.tests.testdata.interface_box_globals.deep

interface Named {
	name string
}

struct Holder {
mut:
	slot ?Named
}

fn read_before_the_box(h Holder) string {
	slot := h.slot or { return 'none' }
	return slot.name
}

fn box_from_the_module() Holder {
	mut h := Holder{}
	h.slot = interface_box_globals.g_plain
	return h
}

fn box_through_an_alias() Holder {
	mut h := Holder{}
	h.slot = boxalias.g_alias
	return h
}

fn box_from_a_nested_module() Holder {
	mut h := Holder{}
	h.slot = deep.g_deep
	return h
}

fn test_a_field_read_sees_a_change_made_after_a_module_global_box() {
	mut c := &interface_box_globals.PlainConc{
		name: 'old'
	}
	interface_box_globals.g_plain = ?&interface_box_globals.PlainConc(c)
	h := box_from_the_module()
	c.name = 'new'
	assert read_before_the_box(h) == 'new'
}

fn test_a_field_read_sees_a_change_made_after_an_aliased_module_global_box() {
	mut c := &interface_box_globals.AliasConc{
		name: 'old'
	}
	interface_box_globals.g_alias = ?&interface_box_globals.AliasConc(c)
	h := box_through_an_alias()
	c.name = 'new'
	assert read_before_the_box(h) == 'new'
}

fn test_a_field_read_sees_a_change_made_after_a_nested_module_global_box() {
	mut c := &deep.DeepConc{
		name: 'old'
	}
	deep.g_deep = ?&deep.DeepConc(c)
	h := box_from_a_nested_module()
	c.name = 'new'
	assert read_before_the_box(h) == 'new'
}
