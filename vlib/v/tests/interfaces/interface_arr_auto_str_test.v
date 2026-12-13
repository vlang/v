interface Interface {
	str() string
}

struct Result[T] {
	data []T
}

struct Foobar {
}

fn (f Foobar) str() string {
	return 'foobar'
}

fn test_interface_array_auto_str() {
	assert Result[Interface]{}.str() == 'Result[Interface]{
    data: []
}'
	assert Result[Foobar]{
		data: [Foobar{}]
	}.str() == 'Result[Foobar]{
    data: [foobar]
}'
}

interface Values {}

fn test_interface_array_init_with_index() {
	a := []Values{len: 4, init: Values(index)}
	assert '${a}' == '[Values(0), Values(1), Values(2), Values(3)]'
}
