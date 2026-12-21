// vtest vflags: -autofree -gc none

// The if that str() of a smartcast interface is lowered to must not free the
// locals of a later scope.
interface Op {
	str() string
}

struct Order {
	by string
}

fn (o Order) str() string {
	return 'ORDER BY ' + o.by
}

struct Limit {
	n int
}

fn (l Limit) str() string {
	return '&LIMIT ' + l.n.str()
}

fn describe(op Op) string {
	match op {
		Order {
			text := op.str()
			order := text.all_after('ORDER BY ')
			return 'Sort by ' + order
		}
		Limit {
			text := op.str()
			limit := text.trim_left('&')
			return 'Keep ' + limit
		}
		else {
			return '?'
		}
	}
}

fn test_smartcast_interface_str_before_scope_with_locals() {
	assert describe(Op(Order{'x'})) == 'Sort by x'
	assert describe(Op(Limit{3})) == 'Keep LIMIT 3'
}

interface Shape {
	area() int
}

struct Sq {
	s int
}

fn (q Sq) area() int {
	return q.s * q.s
}

// The ifs of the interface auto-str lowering (nil check and per-impl
// dispatch) must not free the locals of a later scope either.
fn ref_interface_str_in_branch(iop &Op) string {
	mut out := ''
	if out.len == 0 {
		z := iop.str()
		zz := z + '!'
		out += zz
	}
	return out
}

fn interface_interpolation_before_scope_with_locals(sh Shape) string {
	mut out := ''
	z := '${sh}'
	if z.len > 0 {
		zz := z + '!'
		out += zz
	}
	return out
}

fn test_interface_auto_str_before_scope_with_locals() {
	o := Op(Order{'x'})
	assert ref_interface_str_in_branch(&o) == '&Op(ORDER BY x)!'
	assert interface_interpolation_before_scope_with_locals(Shape(Sq{2})) == 'Shape(Sq{\n    s: 2\n})!'
}
