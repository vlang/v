// vtest vflags: -autofree -gc none

// A field of a by-value parameter that is stored in a field is copied, because
// the caller still owns the parameter and frees the field.
struct Ident {
	schema string
}

struct Conn {
mut:
	schema string
}

fn (mut c Conn) enter(name Ident) {
	c.schema = name.schema
}

fn set_schema(mut c Conn, name Ident) {
	c.schema = name.schema
}

struct Corr {
	name Ident
}

fn corr_of(name Ident) Corr {
	return Corr{
		name: name
	}
}

fn corr_of_field(c Corr) Corr {
	return Corr{
		name: c.name
	}
}

fn corr_of_either(a Corr, b Corr) Corr {
	return Corr{
		name: if a.name.schema != '' {
			a.name
		} else {
			b.name
		}
	}
}

// churn reuses freed buffers, so a dangling string reads different bytes.
fn churn(n int) {
	mut keep := []string{}
	for i in 0 .. n {
		keep << 'zz' + i.str()
	}
}

fn test_param_field_stored_in_field() {
	mut c := Conn{}
	for i in 0 .. 20 {
		s := i.str()
		{
			name := Ident{'b' + s}
			c.enter(name)
		}
		churn(10)
		assert c.schema == 'b' + s
		{
			name := Ident{'c' + s}
			set_schema(mut c, name)
		}
		churn(10)
		assert c.schema == 'c' + s
		mut d := Corr{}
		mut e := Corr{}
		{
			a := Corr{Ident{'d' + s}}
			d = corr_of_field(a)
			e = corr_of_either(Corr{}, a)
		}
		churn(10)
		assert d.name.schema == 'd' + s
		assert e.name.schema == 'd' + s
		f := corr_of(Ident{'f' + s})
		assert f.name.schema == 'f' + s
	}
}

// A sum-type field store (cloned with a generated call) and an indexed field store in
// a `mut` receiver, with a generic instance in the program: the lowered body is
// annotated again and its indexed store must not count as pointer indexing.
type Val = int | string

struct Box {
	v    Val
	name string
	arr  []string
}

struct Holder {
mut:
	v     Val
	name  string
	names []string
	arr   []string
}

fn (mut h Holder) take(b Box) {
	h.v = b.v
	h.names[0] = b.name
}

fn (mut h Holder) take_arr(b Box) {
	h.arr = b.arr
	h.names[0] = 'y'
}

fn gen_name_len[T](b T) int {
	return b.name.len
}

fn test_param_sum_field_stored_with_indexed_store_in_generic_program() {
	mut h := Holder{
		names: ['']
	}
	for i in 0 .. 20 {
		s := i.str()
		{
			b := Box{Val('v' + s), 'x' + s, ['a' + s]}
			h.take(b)
			assert gen_name_len(b) == b.name.len
		}
		churn(10)
		assert h.names == ['x' + s]
		assert h.v == Val('v' + s)
		{
			b := Box{Val(i), 'z', ['q' + s]}
			h.take_arr(b)
		}
		churn(10)
		assert h.names == ['y']
		assert h.arr == ['q' + s]
	}
}
