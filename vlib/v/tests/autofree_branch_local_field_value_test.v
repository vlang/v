// vtest vflags: -autofree -gc none
import os

struct Item {
	name string
}

fn item(n int) Item {
	return Item{'t'.repeat(n)}
}

fn maybe_item(n int) ?Item {
	return Item{'t'.repeat(n)}
}

fn name(n int) string {
	return if n > 0 {
		y := item(n)
		y.name
	} else {
		'none'
	}
}

fn guard_name(n int) string {
	return if x := maybe_item(n) {
		x.name
	} else {
		'none'
	}
}

fn test_branch_local_field_value() {
	n := os.args.len + 5
	assert name(n) == 't'.repeat(n)
	assert guard_name(n) == 't'.repeat(n)
	q := if n > 0 {
		y := item(n)
		y.name
	} else {
		'none'
	}
	assert q == 't'.repeat(n)
}
