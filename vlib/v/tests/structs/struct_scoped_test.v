fn test_a() {
	struct Ak {
		a int
		b int
	}

	cases := [
		Ak{1, 1},
		Ak{2, 2},
	]
	for _, k in cases {
		assert k.a == k.b
	}
	cases_fixed := [
		Ak{1, 1},
		Ak{2, 2},
	]!
	for _, k in cases_fixed {
		assert k.a == k.b
	}
}

fn test_b() {
	struct Ak {
		a int
		b int
		c int
	}

	cases := [
		Ak{1, 2, 2},
		Ak{2, 2, 2},
	]
	for _, k in cases {
		assert k.b == k.c
	}
	cases_fixed := [
		Ak{1, 2, 2},
		Ak{2, 2, 2},
	]!
	for _, k in cases_fixed {
		assert k.b == k.c
	}
}

fn test_anonymous_struct_array() {
	tsts := [struct {
		name: 'Vlang'
		age:  20
	}]
	for tst in tsts {
		assert '${tst}' == "struct {\n    name: 'Vlang'\n    age: 20\n}"
		assert tst.age == 20
		assert tst.name == 'Vlang'
	}
}
