// vtest vflags: -autofree
// The clone of the argument of new_ref must not expand all of the combinations of these types.
struct A0 {
	name  string
	left  S1
	right S1
}

struct B0 {
	text  string
	left  S1
	right S1
}

type S0 = A0 | B0

struct A1 {
	name  string
	left  S2
	right S2
}

struct B1 {
	text  string
	left  S2
	right S2
}

type S1 = A1 | B1

struct A2 {
	name  string
	left  S3
	right S3
}

struct B2 {
	text  string
	left  S3
	right S3
}

type S2 = A2 | B2

struct A3 {
	name  string
	left  S4
	right S4
}

struct B3 {
	text  string
	left  S4
	right S4
}

type S3 = A3 | B3

struct A4 {
	name  string
	left  S5
	right S5
}

struct B4 {
	text  string
	left  S5
	right S5
}

type S4 = A4 | B4

struct A5 {
	name  string
	left  S6
	right S6
}

struct B5 {
	text  string
	left  S6
	right S6
}

type S5 = A5 | B5

struct A6 {
	name  string
	left  S7
	right S7
}

struct B6 {
	text  string
	left  S7
	right S7
}

type S6 = A6 | B6

struct A7 {
	name  string
	left  S8
	right S8
}

struct B7 {
	text  string
	left  S8
	right S8
}

type S7 = A7 | B7

struct A8 {
	name string
}

struct B8 {
	text string
}

type S8 = A8 | B8

fn new_ref[T](v T) &T {
	mut p := unsafe { &T(voidptr(vcalloc(int(sizeof(T))))) }
	unsafe {
		*p = v
	}
	return p
}

fn build(a S0) &S0 {
	return new_ref(a)
}

fn test_generic_argument_of_nested_sum_types() {
	name := 'x'.repeat(3)
	value := S0(A0{
		name: name
		left: S1(B1{
			text: name
		})
	})
	copied := build(value)
	assert copied is A0
	if copied is A0 {
		assert copied.name == 'xxx'
		left := copied.left
		assert left is B1
	}
}
