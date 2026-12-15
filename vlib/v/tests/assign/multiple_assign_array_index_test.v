fn round(a int, b int, c int) (int, int, int) {
	mut ax := a
	mut bx := b
	mut cx := c

	ax += bx
	bx ^= cx
	cx -= 1

	return ax, bx, cx
}

fn round_assignment(mut res []int) {
	_ = res[2]
	res[0], res[1], res[2] = round(res[0], res[1], res[2])
}

fn test_multiple_assign_array_index() {
	mut a := []int{len: 3}
	round_assignment(mut a)

	println(a)
	assert a == [0, 0, -1]
}

pub type IntSlice = []int

pub fn (mut x IntSlice) swap(i int, j int) {
	x[i], x[j] = x[j], x[i]
}

fn test_cross_assign_aliased_array() {
	mut x := IntSlice([11, 22])
	println(x)
	x.swap(0, 1)
	println(x)
	assert x == IntSlice([22, 11])
}

fn test_cross_assign_fixed_array() {
	number := 5
	ans := fib(number)

	println(ans)
	assert ans == 21
}

fn fib(n int) u64 {
	if n <= 0 {
		panic('Bad number')
	}
	return match n {
		1 | 2 {
			1
		}
		else {
			mut pair := [1, 2]!
			for _ in 0 .. n {
				pair[0], pair[1] = pair[1], pair[0] + pair[1]
			}
			pair[1]
		}
	}
}
