type TxPayload = Can | u8

enum Tx {
	empty
	data
	can
}

fn (tx Tx) frame_bytes(payload ?TxPayload) ![]u8 {
	match tx {
		.empty {
			return [u8(tx)]
		}
		.data {
			if payload != none {
				if payload is u8 {
					return [u8(tx), payload]
				}
			}
			return error('Invalid data')
		}
		.can {
			if payload != none {
				if payload is Can {
					return [u8(tx), payload.net]
				}
			}
			return error('Invalid can')
		}
	}
}

struct Can {
	net u8
}

fn test_optional_payload_in_match() {
	assert Tx.empty.frame_bytes(none)! == [u8(0)]
	assert Tx.data.frame_bytes(u8(123))! == [u8(1), 123]
}

struct Null {}

type Id = Null | int | string

fn normalize_id(id ?Id) Id {
	if id == none {
		return Null{}
	}
	match id {
		int { return id }
		string { return id }
		Null { return id }
	}

	return Null{}
}

fn test_match_option_sumtype_after_none_guard() {
	assert normalize_id(?Id(5)) == Id(5)
}

fn is_opt(f Foo) bool {
	return match f {
		Baz {
			false
		}
		// vfmt off
		?Bar {
			true
		}
		// vfmt on
	}
}

fn test_match_optional_variant() {
	dump(is_opt(Foo(?Bar(none))))
	dump(is_opt(Foo(Baz{})))
}

struct Baz {}

struct Bar {}

type Foo = ?Bar | Baz

struct Empty {
}

type Elem = int | Empty

fn new_elems(elems ...?int) []Elem {
	mut out := []Elem{}
	for elem in elems {
		if elem == none {
			out << Empty{}
		} else {
			out << elem
		}
	}
	return out
}

fn test_variadic_options_to_sumtype_array() {
	elems := new_elems(0, none, 2)
	assert '${elems}' == '[Elem(0), Elem(Empty{}), Elem(2)]'
}
