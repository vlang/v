// A call argument that is a pointer to a sum type, smart-cast to a variant, is saved in
// a snapshot before a later argument with `!` runs. The snapshot must be a pointer to
// the variant.
struct SnapAa {
mut:
	name string
}

struct SnapBb {
	n int
}

type SnapEe = SnapAa | SnapBb

fn snap_by_ref(a &SnapAa, name string) string {
	return a.name + name
}

fn snap_by_value(a SnapAa, name string) string {
	return a.name + name
}

fn snap_by_mut(mut a SnapAa, name string) {
	a.name += name
}

fn snap_suffix(s string) !string {
	if s == '' {
		return error('empty')
	}
	return s + '!'
}

fn snap_run(mut es []SnapEe) ![]string {
	mut out := []string{}
	for i in 0 .. es.len {
		e := unsafe { &es[i] }
		match e {
			SnapAa {
				out << snap_by_ref(e, snap_suffix(e.name)!)
				out << snap_by_value(e, snap_suffix(e.name)!)
			}
			SnapBb {}
		}
		mut m := unsafe { &es[i] }
		match mut m {
			SnapAa {
				snap_by_mut(mut m, snap_suffix(m.name)!)
			}
			SnapBb {}
		}
	}
	return out
}

fn test_smartcast_pointer_arg_before_propagation() {
	mut es := [SnapEe(SnapAa{'x'}), SnapEe(SnapBb{1})]
	assert snap_run(mut es)! == ['xx!', 'xx!']
	assert (es[0] as SnapAa).name == 'xx!'
}
