// vtest vflags: -autofree -gc none
struct Identifier {
	name string
}

struct Cursor {
	table ?Identifier
}

fn test_if_guard_keeps_local_option() {
	mut table := ?Identifier(none)
	table = Identifier{'t'.repeat(2)}
	if t := table {
		assert t.name == 'tt'
	}
	c := &Cursor{
		table: table
	}
	ct := c.table or { panic('table was moved out by the if guard') }
	assert ct.name == 'tt'
}

fn test_if_guard_in_loop_keeps_local_option() {
	table := ?Identifier(Identifier{'t'.repeat(2)})
	mut seen := 0
	for _ in 0 .. 3 {
		if t := table {
			assert t.name == 'tt'
			seen++
		}
	}
	assert seen == 3
}

fn heap_string(s string, n int) string {
	return s.repeat(n)
}

fn test_if_guard_repeated_on_direct_string() {
	s := ?string(heap_string('ab', 3))
	for _ in 0 .. 3 {
		if v := s {
			assert v == 'ababab'
		}
	}
	v := s or { panic('the string was moved out by the if guard') }
	assert v == 'ababab'
}

struct Resource {
	name  string
	frees &int
}

fn (mut r Resource) free() {
	unsafe {
		(*r.frees)++
	}
}

fn guard_resource_twice(frees &int) {
	r := ?Resource(Resource{heap_string('r', 2), frees})
	if v := r {
		assert v.name == 'rr'
	}
	if v := r {
		assert v.name == 'rr'
	}
	// The guards borrow the payload, so only r frees it, when it goes out of
	// scope.
	assert *frees == 0
}

fn test_if_guard_repeated_on_custom_free() {
	mut frees := 0
	guard_resource_twice(&frees)
	assert frees == 1
}

// Moving the guard binding out (returning it, or pushing it into an array) moves its
// source, so the source doesn't free the payload as well.
fn guard_returned(n int) ?string {
	mut s := ?string(none)
	if n > 0 {
		s = 'r'.repeat(n)
	}
	if v := s {
		return v
	}
	return none
}

fn guard_pushed(n int) []string {
	mut out := []string{}
	mut s := ?string(none)
	s = 'p'.repeat(n)
	if v := s {
		out << v
	}
	return out
}

fn first_error() ! {
	mut first_err := ?IError(none)
	for i in 0 .. 4 {
		if i == 2 && first_err == none {
			first_err = error('bad ${i}'.repeat(2))
		}
	}
	if err := first_err {
		return err
	}
}

fn test_moving_the_guard_binding_out_moves_the_source() {
	for _ in 0 .. 3 {
		assert guard_returned(2) or { '' } == 'rr'
		assert guard_returned(0) == none
		assert guard_pushed(3) == ['ppp']
		mut msg := ''
		first_error() or { msg = err.msg() }
		assert msg == 'bad 2bad 2'
	}
}

struct Counted {
mut:
	p &int = unsafe { nil }
}

fn new_counted(n int) Counted {
	mut p := unsafe { &int(malloc(8)) }
	unsafe {
		*p = n
	}
	return Counted{p}
}

@[unsafe]
fn (mut c Counted) free() {
	unsafe { free(c.p) }
	c.p = unsafe { nil }
}

fn (c Counted) clone() Counted {
	return new_counted(*c.p)
}

struct Folded {
mut:
	value ?Counted
}

fn folded_value(folded &Folded) Counted {
	if value := folded.value {
		return value
	}
	return new_counted(0)
}

// A guard binding of a field of a parameter is returned as a copy: the caller frees it,
// and the field keeps its own value.
fn test_returning_a_guard_binding_of_a_parameter_field_copies_it() {
	mut folded := &Folded{
		value: new_counted(7)
	}
	for _ in 0 .. 3 {
		v := folded_value(folded)
		assert *v.p == 7
	}
	if value := folded.value {
		assert *value.p == 7
	}
}
