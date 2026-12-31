module main

fn double(x int) int
	requires
		x >= 0 && x <= 100
	ensures
		result >= 0
{
	return x * 2
}

fn main() {
	println(double(2))
}
