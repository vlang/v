// A smartcast pointer passed by implicit reference is snapshotted before a later
// argument hoists a `!` call's prelude. The snapshot must keep the variant type
// of the branch, not the sum storage type of the expression (#35431).
struct Aa {
	name string
}

struct Bb {
	n int
}

type Ee = Aa | Bb

fn copy_a(a &Aa, name string) Aa {
	return Aa{name}
}

fn suffix(s string) !string {
	if s == '' {
		return error('empty')
	}
	return s + '!'
}

fn collect_names(es []Ee) ![]Aa {
	mut out := []Aa{}
	for i in 0 .. es.len {
		e := unsafe { &es[i] }
		match e {
			Aa {
				out << copy_a(e, suffix(e.name)!)
			}
			Bb {}
		}
	}
	return out
}

fn test_smartcast_reference_argument_before_result_call_argument() {
	got := collect_names([Ee(Aa{'x'}), Ee(Bb{1})])!
	assert got.len == 1
	assert got[0].name == 'x!'
}

struct Counter {
mut:
	n int
}

type Shape = Bb | Counter

fn same_counter(c &Counter, _ string) &Counter {
	return unsafe { c }
}

fn bump(mut c Counter, by string) {
	c.n += by.len
}

fn (mut c Counter) add(by string) {
	c.n += by.len
}

fn read_shape(s Shape) !int {
	return match s {
		Counter { same_counter(s, suffix('a')!).n }
		Bb { s.n }
	}
}

// A mutable argument needs the storage of the smartcast value, not a copy of it.
fn test_mutable_smartcast_argument_before_result_call_argument() {
	mut shape := Shape(Counter{ n: 1 })
	if mut shape is Counter {
		bump(mut shape, suffix('a')!)
		assert shape.n == 3
		shape.add(suffix('ab')!)
		assert shape.n == 6
	} else {
		assert false
	}
	assert read_shape(shape)! == 6
	assert (shape as Counter).n == 6
}

interface Labeled {
	label string
}

struct Tag {
mut:
	label string
}

fn relabel(mut tag Tag, label string) {
	tag.label = label
}

fn label_of(tag &Tag, _ string) string {
	return tag.label
}

fn test_interface_smartcast_argument_before_result_call_argument() {
	mut original := &Tag{ label: 'old' }
	mut item := Labeled(original)
	if mut item is Tag {
		relabel(mut item, suffix('new')!)
		assert item.label == 'new!'
		assert label_of(item, suffix('x')!) == 'new!'
	} else {
		assert false
	}
	assert original.label == 'new!'
}
