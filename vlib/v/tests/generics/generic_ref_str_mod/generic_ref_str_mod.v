module generic_ref_str_mod

// Matrix is a generic struct whose custom str() has a pointer receiver.
pub struct Matrix[T] {
pub mut:
	m    int
	data []T
}

// Matrix.new returns a pointer to a new matrix, through an explicit generic static call.
pub fn Matrix.new[T](m int) &Matrix[T] {
	return &Matrix[T]{
		m:    m
		data: []T{len: m}
	}
}

// Matrix.new_value returns a new matrix by value.
pub fn Matrix.new_value[T](m int) Matrix[T] {
	return Matrix[T]{
		m:    m
		data: []T{len: m}
	}
}

// new_matrix returns a pointer to a new matrix, through an explicit generic function call.
pub fn new_matrix[T](m int) &Matrix[T] {
	return Matrix.new[T](m)
}

// str is used instead of the automatic struct formatter.
pub fn (o &Matrix[T]) str() string {
	return 'custom ${o.m}'
}
