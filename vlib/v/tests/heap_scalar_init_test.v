// `&int{n}` allocates the value on the heap, so the pointer stays valid after the return.
type Meters = int

struct Counter {
	value &int
}

fn make_counter(n int) Counter {
	return Counter{
		value: &int{n}
	}
}

fn new_int(n int) &int {
	return &int{n}
}

fn new_f64(x f64) &f64 {
	return &f64{x}
}

fn new_meters(n int) &Meters {
	return &Meters{n}
}

fn new_value[T](x T) &T {
	return &T{x}
}

fn new_pair[T]() &T {
	return &T{3, 5}
}

fn test_scalar_init_with_address_is_on_the_heap() {
	a := make_counter(1)
	b := make_counter(2)
	assert *a.value == 1
	assert *b.value == 2
	assert voidptr(a.value) != voidptr(b.value)
	c := new_int(3)
	d := new_f64(4.5)
	e := new_meters(5)
	f := new_int(6)
	assert *c == 3 && *d == 4.5 && *e == Meters(5) && *f == 6
	mut kept := []&int{}
	for i in 0 .. 3 {
		kept << &int{i}
	}
	assert kept.map(*it) == [0, 1, 2]
}

fn test_generic_init_with_address_is_on_the_heap() {
	a := new_value[int](7)
	b := new_value[f64](8.5)
	c := new_pair[[2]int]()
	d := new_pair[[]int]()
	e := new_pair[[2]int]()
	assert *a == 7 && *b == 8.5
	assert *c == [3, 5]! && *d == [3, 5] && *e == [3, 5]!
}
