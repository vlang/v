// vtest vflags: -autofree -gc none

// `return T{...p}`, where `p` is a by-value parameter, copies the fields that it
// does not replace, as `return p` does. The caller still frees its argument,
// so the result must not share the argument's strings.
struct Name {
	text string
}

struct Seq {
	name Name
mut:
	value int
}

fn (s Seq) with_value(value int) Seq {
	return Seq{
		...s
		value: value
	}
}

fn load(i int) Seq {
	current := Seq{Name{'n' + i.str()}, 1}
	return current.with_value(2)
}

// churn reuses freed buffers, so a dangling string reads different bytes.
fn churn(n int) {
	mut keep := []string{}
	for i in 0 .. n {
		keep << 'zz' + i.str()
	}
}

fn test_returned_struct_update_param() {
	for i in 0 .. 20 {
		s := load(i)
		churn(10)
		assert s.name.text == 'n' + i.str()
		assert s.value == 2
	}
}
