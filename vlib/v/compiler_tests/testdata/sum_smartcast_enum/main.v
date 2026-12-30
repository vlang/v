enum Kind {
	one
	two
}

type Parent = Kind | string

fn main() {
	match arguments()[1] {
		'smartcast' {
			parent := Parent(Kind.two)
			if parent is Kind && parent == .two {
				println('ok')
			}
		}
		'infix' {
			assert 5 * 5 == 77
		}
		else { panic('unknown case') }
	}
}
