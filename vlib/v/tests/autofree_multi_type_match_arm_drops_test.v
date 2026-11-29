// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree -gc none
// A match arm with more than one type is emitted once for each type, and each copy has its
// own scope, so the drops of a later branch stay in that branch.
struct Fetch {
	text string
}

type Body = Fetch | int

struct Select {
	body  Body
	fetch ?Fetch
	order []string
	text  string
}

struct Insert {
	table string
}

struct Delete {
	table string
	where ?Fetch
}

type Stmt = Delete | Insert | Select

fn plan(stmt Stmt) !int {
	if stmt is Insert {
		return error('not a query')
	}
	return 1
}

fn resolve(stmt Stmt) !int {
	match stmt {
		Delete, Select {
			return plan(stmt)!
		}
		Insert {
			fallback := ?Select(Select{Body(1), none, [stmt.table.repeat(2)], stmt.table.repeat(3)})
			if query := fallback {
				return plan(query)! + query.order.len
			}
		}
	}
	return 0
}

// check is resolve without the returns in the match, so each copy of the arm reaches its end.
fn check(stmt Stmt) !int {
	mut n := 0
	match stmt {
		Delete, Select {
			n += plan(stmt)!
		}
		Insert {
			fallback := ?Select(Select{Body(1), none, [stmt.table.repeat(2)], stmt.table.repeat(3)})
			if query := fallback {
				n += plan(query)! + query.order.len
			}
		}
	}
	return n
}

fn test_a_later_branch_drops_its_locals_in_its_own_branch() {
	n := 2
	assert resolve(Insert{'t'.repeat(n)})! == 2
	assert resolve(Delete{'t'.repeat(n), none})! == 1
	assert resolve(Select{Body(1), none, []string{}, 's'.repeat(n)})! == 1
	assert check(Insert{'t'.repeat(n)})! == 2
	assert check(Delete{'t'.repeat(n), none})! == 1
	assert check(Select{Body(1), none, []string{}, 's'.repeat(n)})! == 1
}
