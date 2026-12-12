@[type]
enum Nums {
	one = 1
	two = 2
	ten = 10
}

fn test_enum_value_formatting() {
	mut str := []string{}
	$for n in Nums.values {
		str << '${n.name} ${n.value} ${n.value:d} ${int(n.value)} | ${n.value:o} ${n.value:x} ${n.value:X} ${n.value:b}'
	}
	assert str == ['one one 1 1 | 1 1 1 1', 'two two 2 2 | 2 2 2 10', 'ten ten 10 10 | 12 a A 1010']
}

enum Color {
	red  = 1 + 1   @[json: 'Red']
	blue = 10 / 2  @[json: 'Blue']
}

fn test_enum_values_with_json_attributes() {
	$for e in Color.values {
		if e.name == 'red' {
			assert e.value == Color.red
		} else if e.name == 'blue' {
			assert e.value == Color.blue
		}
	}
}
