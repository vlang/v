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
