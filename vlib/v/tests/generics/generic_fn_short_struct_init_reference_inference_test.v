// vtest vflags: -w
import v.tests.testdata.generic_method_values

@[heap]
struct Logger {}

struct SaveParams[T] {
	object &T
}

fn (mut l Logger) save[T](p SaveParams[T]) string {
	return generic_method_values.field_text(p.object, quote: true)
}

struct Object {
	s1 string = 'a string'
}

fn test_generic_fn_short_struct_init_reference_inference() {
	mut logger := &Logger{}
	assert logger.save(object: &Object{}) == '"a string"'
}
