struct Holder[T] {
	v T
}

fn mk[T]() Holder[T] {
	return Holder[T]{}
}

fn main() {
	q := mk[chan int]()
	println(typeof(q).name)
}
