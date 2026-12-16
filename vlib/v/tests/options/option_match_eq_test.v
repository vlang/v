module main

enum Test {
	a
	b
}

type Sumtype = Test | int

fn test_match_optional_sumtype_equality() {
	t := ?Sumtype(Test.a)
	match true {
		t == ?Sumtype(5) {
			assert false
		}
		t == ?Sumtype(Test.a) {
			assert true
		}
		else {
			assert false
		}
	}
}

enum A_ {
	b
	c
	d
	e
}

fn test_match_optional_enum_equality() {
	mut a := ?A_(none)
	a = .c
	match true {
		a == ?A_(.b) {
			assert false
		}
		a == ?A_(.c) {
			assert true
		}
		a == ?A_(.d) {
			assert false
		}
		else {
			assert false
		}
	}
}

fn test_match_case_with_option_propagation() {
	v := match 12 {
		12 {
			x := if true { 'b' } else { some_func()? }
			assert x == 'b'
			x
		}
		else {
			none
		}
	}

	assert v? == 'b'
}

fn some_func() ?string {
	return 'a'
}

fn test_match_infers_option_from_none() {
	a := match 1 {
		0 { none }
		else { 1 }
	}

	assert '${a}' == 'Option(1)'

	b := match 2 {
		0 { none }
		2 { none }
		else { 1 }
	}

	assert '${b}' == 'Option(none)'

	c := match 2 {
		0 { 1 }
		2 { 2 }
		else { none }
	}

	assert '${c}' == 'Option(2)'
}
