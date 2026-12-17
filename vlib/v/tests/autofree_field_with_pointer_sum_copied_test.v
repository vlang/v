// vtest vflags: -autofree -gc none

// A field of a local that holds a sum with a pointer variant is copied into a
// struct literal, because the local still frees the field.
struct Node {
	name string
}

type Expr = &Node | string

struct Ident {
	name string
	expr Expr
}

struct Parsed {
	id     Ident
	tokens []string
}

fn parse(s string) Parsed {
	return Parsed{
		id:     Ident{'x' + s, Expr('e' + s)}
		tokens: ['t' + s]
	}
}

fn rewrap(s string) Parsed {
	parsed := parse(s)
	return Parsed{
		id:     parsed.id
		tokens: parsed.tokens
	}
}

fn rewrap_local(s string) Parsed {
	parsed := parse(s)
	out := Parsed{
		id: parsed.id
	}
	return out
}

// churn reuses freed buffers, so a dangling string reads different bytes.
fn churn(n int) {
	mut keep := []string{}
	for i in 0 .. n {
		keep << 'zz' + i.str()
	}
}

fn test_field_with_pointer_sum_copied_into_struct() {
	for i in 0 .. 20 {
		s := i.str()
		a := rewrap(s)
		b := rewrap_local(s)
		churn(10)
		assert a.id.name == 'x' + s
		assert a.tokens == ['t' + s]
		assert b.id.name == 'x' + s
		expr := a.id.expr
		if expr is string {
			assert expr == 'e' + s
		} else {
			assert false
		}
	}
}
