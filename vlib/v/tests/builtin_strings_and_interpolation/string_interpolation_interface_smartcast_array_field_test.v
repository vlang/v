// Interpolating an array field of a smartcast interface value must read the
// concrete value once, not smartcast the interface a second time.
struct Rows {
mut:
	codes [3]int
	list  []int
	name  string
}

interface Rowser {}

struct DetailError {
	Error
	codes [3]int
	list  []string
}

fn fail(list []string) ! {
	return DetailError{
		codes: [1, 2, 3]!
		list:  list
	}
}

fn test_interface_smartcast_array_fields() {
	r := Rowser(Rows{
		codes: [1, 2, 3]!
		list:  [4, 5]
		name:  'r'
	})
	if r is Rows {
		assert '${r.codes} ${r.list} ${r.name}' == '[1, 2, 3] [4, 5] r'
	} else {
		assert false
	}
	p := Rowser(&Rows{
		codes: [7, 8, 9]!
		list:  [6]
	})
	if p is &Rows {
		assert '${p.codes} ${p.list}' == '[7, 8, 9] [6]'
	} else {
		assert false
	}
}

fn test_ierror_smartcast_array_fields() {
	fail(['a', 'b']) or {
		if err is DetailError {
			assert '${err.codes} ${err.list}' == "[1, 2, 3] ['a', 'b']"
			return
		}
	}
	assert false
}

struct Inner {
	codes [2]int
}

struct Nested {
	inner Inner
	m     map[string]int
}

fn test_interface_match_smartcast_array_fields() {
	values := [Rowser(Rows{
		codes: [1, 2, 3]!
		list:  [4]
		name:  'v'
	}), Rowser(&Rows{
		codes: [5, 6, 7]!
		list:  [8, 9]
		name:  'p'
	}), Rowser(Nested{
		inner: Inner{
			codes: [3, 4]!
		}
		m:     {
			'a': 1
		}
	})]
	mut got := []string{}
	for v in values {
		match v {
			Rows {
				got << '${v.codes} ${v.list} ${v.name}'
			}
			&Rows {
				got << '${v.codes} ${v.list} ${v.name}'
			}
			Nested {
				got << '${v.inner.codes} ${v.m}'
			}
			else {
				got << 'other'
			}
		}
	}
	assert got == ['[1, 2, 3] [4] v', '[5, 6, 7] [8, 9] p', "[3, 4] {'a': 1}"]
}

fn test_interface_mut_smartcast_array_fields() {
	mut r := Rowser(Rows{
		codes: [1, 2, 3]!
		list:  [4]
	})
	if mut r is Rows {
		r.codes[0] = 10
		r.list << 5
		assert '${r.codes} ${r.list}' == '[10, 2, 3] [4, 5]'
	} else {
		assert false
	}
	if r is Rows {
		assert '${r.codes} ${r.list}' == '[10, 2, 3] [4, 5]'
	}
	mut rows := &Rows{
		codes: [7, 8, 9]!
	}
	mut p := Rowser(rows)
	if mut p is &Rows {
		p.codes[2] = 90
		assert '${p.codes}' == '[7, 8, 90]'
	} else {
		assert false
	}
	// The smartcast wrote through the same pointer.
	assert '${rows.codes}' == '[7, 8, 90]'
}

fn test_ierror_match_smartcast_array_fields() {
	fail(['x']) or {
		match err {
			DetailError {
				assert '${err.codes} ${err.list}' == "[1, 2, 3] ['x']"
				return
			}
			else {}
		}
	}
	assert false
}
