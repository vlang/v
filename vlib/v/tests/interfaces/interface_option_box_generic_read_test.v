// A field read through an interface must see the object it boxes when the object
// reached `?Interface` inside a generic function, also in a function placed before the
// one that boxes it: from a `?&T` field of a generic struct, a `?&T` parameter, a `&T`
// parameter converted to the interface, and a `?&T` passed on to a second generic
// function. A box inside a generic function makes every implementer of its interface
// dispatch, so each way has its own interface: one that is not recognised cannot be
// hidden by another that is.
interface FieldNamed {
	name string
}

interface OptParamNamed {
	name string
}

interface PtrParamNamed {
	name string
}

interface NestedNamed {
	name string
}

interface CallNamed {
	name string
}

interface IndexNamed {
	name string
}

struct FieldHolder {
mut:
	slot ?FieldNamed
}

struct OptParamHolder {
mut:
	slot ?OptParamNamed
}

struct PtrParamHolder {
mut:
	slot ?PtrParamNamed
}

struct NestedHolder {
mut:
	slot ?NestedNamed
}

struct CallHolder {
mut:
	slot ?CallNamed
}

struct IndexHolder {
mut:
	slot ?IndexNamed
}

struct SrcOpt[T] {
	f ?&T
}

@[heap]
struct Conc {
mut:
	name string
}

fn read_field_before_the_box(h FieldHolder) string {
	slot := h.slot or { return 'none' }
	return slot.name
}

fn read_opt_param_before_the_box(h OptParamHolder) string {
	slot := h.slot or { return 'none' }
	return slot.name
}

fn read_ptr_param_before_the_box(h PtrParamHolder) string {
	slot := h.slot or { return 'none' }
	return slot.name
}

fn read_nested_before_the_box(h NestedHolder) string {
	slot := h.slot or { return 'none' }
	return slot.name
}

fn read_call_before_the_box(h CallHolder) string {
	slot := h.slot or { return 'none' }
	return slot.name
}

fn read_index_before_the_box(h IndexHolder) string {
	slot := h.slot or { return 'none' }
	return slot.name
}

fn box_from_a_field[T](s SrcOpt[T]) FieldHolder {
	mut h := FieldHolder{}
	h.slot = s.f
	return h
}

fn box_from_an_option_parameter[T](c ?&T) OptParamHolder {
	mut h := OptParamHolder{}
	h.slot = c
	return h
}

fn box_from_a_pointer_parameter[T](c &T) PtrParamHolder {
	mut h := PtrParamHolder{}
	h.slot = PtrParamNamed(c)
	return h
}

fn box_in_an_inner_function[T](c ?&T) NestedHolder {
	mut h := NestedHolder{}
	h.slot = c
	return h
}

fn box_through_an_outer_function[T](c ?&T) NestedHolder {
	return box_in_an_inner_function(c)
}

fn pass_on[T](c &T) &T {
	return c
}

fn box_from_a_call[T](c &T) CallHolder {
	mut h := CallHolder{}
	h.slot = CallNamed(pass_on(c))
	return h
}

fn box_from_an_element[T](cs []&T) IndexHolder {
	mut h := IndexHolder{}
	h.slot = IndexNamed(cs[0])
	return h
}

fn test_a_field_read_sees_a_change_made_after_a_generic_field_box() {
	mut c := &Conc{
		name: 'old'
	}
	h := box_from_a_field(SrcOpt[Conc]{ f: c })
	c.name = 'new'
	assert read_field_before_the_box(h) == 'new'
}

fn test_a_field_read_sees_a_change_made_after_a_generic_option_parameter_box() {
	mut c := &Conc{
		name: 'old'
	}
	h := box_from_an_option_parameter[Conc](?&Conc(c))
	c.name = 'new'
	assert read_opt_param_before_the_box(h) == 'new'
}

fn test_a_field_read_sees_a_change_made_after_a_generic_pointer_parameter_box() {
	mut c := &Conc{
		name: 'old'
	}
	h := box_from_a_pointer_parameter(c)
	c.name = 'new'
	assert read_ptr_param_before_the_box(h) == 'new'
}

fn test_a_field_read_sees_a_change_made_after_a_nested_generic_box() {
	mut c := &Conc{
		name: 'old'
	}
	h := box_through_an_outer_function[Conc](?&Conc(c))
	c.name = 'new'
	assert read_nested_before_the_box(h) == 'new'
}

fn test_a_field_read_sees_a_change_made_after_a_generic_call_result_box() {
	mut c := &Conc{
		name: 'old'
	}
	h := box_from_a_call(c)
	c.name = 'new'
	assert read_call_before_the_box(h) == 'new'
}

fn test_a_field_read_sees_a_change_made_after_a_generic_element_box() {
	mut c := &Conc{
		name: 'old'
	}
	h := box_from_an_element([c])
	c.name = 'new'
	assert read_index_before_the_box(h) == 'new'
}
