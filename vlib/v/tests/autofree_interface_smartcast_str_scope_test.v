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
