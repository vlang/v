struct Fl {
	a f64
}

struct Fa {
	a [2]f64
	b []f64
}

type Su = f64 | int

fn main() {
	z := 0.0
	n := -z
	nan := z / z
	m1 := {
		'a': z
	}
	m2 := {
		'a': n
	}
	println(m1 == m2)
	println(m1 != m2)
	m3 := {
		'a': nan
	}
	println(m3 == m3)
	println(Fa{ b: [z] } == Fa{ b: [n] })
	m4 := {
		'a': Fl{z}
	}
	m5 := {
		'a': Fl{n}
	}
	println(m4 == m5)
	m6 := {
		'a': [z]
	}
	m7 := {
		'a': [n]
	}
	println(m6 == m7)
	m8 := {
		1: [f32(1.5), 2.5]
	}
	mut m9 := {
		1: [f32(1.5), 2.5]
	}
	println(m8 == m9)
	m9[1][0] = 3
	println(m8 == m9)
}
