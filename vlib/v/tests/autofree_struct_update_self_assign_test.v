// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree -gc none -enable-globals
// `x = T{...x, field: value}` moves the fields it doesn't name into the new value, so the
// assignment may only drop the old value's replaced fields.
__global closed = []int{}

struct Inner {
	label string
}

struct Func {
	name      string
	arg_names []string
	inner     Inner
	n         int
}

fn text(s string) string {
	return s.repeat(2)
}

fn with_names(func Func) Func {
	mut f := func
	if f.arg_names.len == 0 {
		f = Func{
			...f
			arg_names: ['x']
		}
	}
	return f
}

fn test_struct_update_of_a_param_copy() {
	f := with_names(Func{
		name: text('abs')
	})
	assert f.name == 'absabs'
	assert f.arg_names == ['x']
}

fn test_struct_update_in_a_loop() {
	mut f := Func{text('abs'), [text('a')], Inner{text('in')}, 1}
	for i in 0 .. 3 {
		f = Func{
			...f
			n:         i
			arg_names: f.arg_names.map(it + 'x')
		}
	}
	assert f.name == 'absabs'
	assert f.arg_names == ['aaxxx']
	assert f.inner.label == 'inin'
	assert f.n == 2
}

fn test_struct_update_replacing_a_nested_struct() {
	mut f := Func{text('abs'), [text('a')], Inner{text('in')}, 1}
	f = Func{
		...f
		inner: Inner{text('new')}
	}
	assert f.name == 'absabs'
	assert f.arg_names == ['aa']
	assert f.inner.label == 'newnew'
}

struct Resource {
	fd int
}

fn (mut r Resource) free() {
	closed << r.fd
}

fn reopen() {
	mut r := Resource{1}
	r = Resource{
		...r
		fd: 2
	}
}

// A type with its own `free()` is still released as a whole, so the replaced descriptor
// is closed.
fn test_struct_update_of_a_type_with_its_own_free() {
	closed.clear()
	reopen()
	assert closed == [1, 2]
}
