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
