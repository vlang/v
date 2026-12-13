struct Empty {
}

type Sum = int | Empty

fn do_generic[T](val T) T {
	$for v in Sum.variants {
		if val is v {
			return T(v)
		}
	}
	return T{}
}

fn test_empty_cast() {
	assert do_generic(Sum(0)) == Sum(0)
	assert do_generic(Sum(Empty{})) == Sum(Empty{})
}

struct Struct {}

type SumType = Struct | int

fn (d Struct) a[T]() T {
	return T{}
}

fn test_generic_pointer_to_sumtype_with_empty_variant() {
	s := Struct{}
	x := s.a[&SumType]()
	assert x is Struct
	println('first assert passed')
	println(x)
	assert x is Struct
	println('second assert passed')
}
