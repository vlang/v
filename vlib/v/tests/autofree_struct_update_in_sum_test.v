// vtest vflags: -autofree -gc none

// A struct update wrapped in a sum moves the inherited fields of its base, as
// an update that is not wrapped does, so the base does not free them again.
struct Col {
	name     string
	not_null bool
}

struct Other {
	n int
}

type Elem = Col | Other

fn set_not_null(elements []Elem, c Col) []Elem {
	column := c
	mut new_elements := elements.clone()
	not_null_column := Elem(Col{
		...column
		not_null: true
	})
	new_elements[0] = not_null_column
	return new_elements
}

fn name_of(n int) string {
	return 'col' + n.str()
}

fn test_struct_update_wrapped_in_sum() {
	for i in 0 .. 10 {
		out := set_not_null([Elem(Other{1})], Col{name_of(i), false})
		col := out[0] as Col
		assert col.not_null
		assert col.name == name_of(i)
	}
}
