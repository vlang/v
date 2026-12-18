// vtest vflags: -autofree -gc none

// An `else if x := opt` lowers to a block that the checker does not see as a
// scope. Each scope after it must still get its own cleanup.
struct Ident {
	sub string
}

struct Derived {
	as  Ident
	ref ?Ident
}

struct Star {}

type Item = Derived | Star

fn names(items []Item) []string {
	mut result := []string{}
	for item in items {
		if item is Derived {
			reference := item.ref
			mut name := 'COL${result.len + 1}'
			if item.as.sub != '' {
				name = item.as.sub
			} else if column := reference {
				name = column.sub
			}
			col := Ident{
				sub: name
			}
			long := if column := reference {
				column.sub.len > 3
			} else {
				false
			}
			result << '${col.sub} ${long}'
		}
	}
	return result
}

fn test_else_if_guard_before_if_value() {
	got := names([Item(Derived{}), Item(Derived{Ident{}, Ident{'abcd'}}),
		Item(Derived{Ident{'x'}, none})])
	assert got == ['COL1 false', 'abcd true', 'x false']
}
