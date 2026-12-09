// vtest vflags: -autofree -gc none
// Cgen finds the drops of each `break` and `continue` by their order. A `break` that the
// transformer adds to a loop must not take the drops of a later `break` or `continue`:
// the C code then dropped `column` before it was declared, and didn't drop it at the
// `continue`.
struct Name {
	s string
}

fn (n Name) clone() Name {
	return Name{n.s.clone()}
}

struct Column {
	name Name
	def  ?&Name
}

struct Rows {
	columns []Column
mut:
	idx int
}

fn (mut r Rows) next() ?int {
	if r.idx >= 2 {
		return none
	}
	r.idx++
	return r.idx
}

fn new_columns() []Column {
	return [Column{
		name: Name{'ab'.repeat(1)}
	}]
}

// The loop over an iterator breaks when `next()` returns none.
fn sum_over_iterator(rows Rows, skip bool) int {
	mut n := 0
	for row in rows {
		for column in rows.columns {
			if skip {
				n += row
				continue
			}
			n += column.name.s.len
		}
	}
	return n
}

fn first_over_iterator(rows Rows) int {
	mut n := 0
	for _ in rows {
		for column in rows.columns {
			n += column.name.s.len
			break
		}
	}
	return n
}

fn limit(n int) ?int {
	if n < 0 {
		return none
	}
	return n
}

// A condition that needs statements before it breaks when it is false.
fn sum_with_cond_prelude(columns []Column, skip bool) int {
	mut n := 0
	mut k := 0
	for k < (limit(3) or { 0 }) {
		k++
		for column in columns {
			if skip {
				n++
				continue
			}
			n += column.name.s.len
		}
	}
	return n
}

// An unsigned loop up to its maximum breaks before its post would overflow.
fn sum_unsigned_to_max(columns []Column, skip bool) int {
	mut n := 0
	for i := u8(250); i <= 255; i++ {
		for column in columns {
			if skip {
				n += int(i)
				continue
			}
			n += column.name.s.len
		}
	}
	return n
}

fn test_added_break_keeps_loop_control_drops() {
	rows := Rows{
		columns: new_columns()
	}
	columns := new_columns()
	for _ in 0 .. 3 {
		assert sum_over_iterator(rows, false) == 4
		assert sum_over_iterator(rows, true) == 3
		assert first_over_iterator(rows) == 4
		assert sum_with_cond_prelude(columns, false) == 6
		assert sum_with_cond_prelude(columns, true) == 3
		assert sum_unsigned_to_max(columns, false) == 12
		assert sum_unsigned_to_max(columns, true) == 1515
	}
	assert columns[0].name.s == 'ab'
}
