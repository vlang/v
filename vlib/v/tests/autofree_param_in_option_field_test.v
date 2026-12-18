// vtest vflags: -autofree -gc none

// A by-value parameter stored in an option field is copied, the same as one
// stored in a plain field, because the caller still frees its argument.
struct Index {
	name    string
	columns []string
}

struct Op {
	index ?Index
}

fn new_op(index Index) &Op {
	return &Op{index}
}

fn make(n int) &Op {
	mut best := &Op{}
	for index in [Index{'i${n}', ['a${n}', 'b${n}']}] {
		best = new_op(index)
	}
	// Reuses the memory of the freed loop value.
	other := [Index{'x${n}', ['y${n}', 'z${n}']}]
	assert other.len == 1
	return best
}

fn test_param_in_option_field() {
	op := make(1)
	index := op.index or { panic('none') }
	assert index.name == 'i1'
	assert index.columns == ['a1', 'b1']
}
