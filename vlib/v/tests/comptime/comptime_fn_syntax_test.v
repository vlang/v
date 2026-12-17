comptime fn word(bits int) type {
	if bits <= 32 {
		return u32
	}
	return u64
}

type Word = $word(32)

struct Packet {
	data $word(64)
}

comptime fn fib(n int) int {
	if n < 2 {
		return n
	}
	return fib(n - 1) + fib(n - 2)
}

pub comptime fn twice(x int) int {
	return x * 2
}

@[inline]
comptime fn last[T](a []T) T {
	return a[a.len - 1]
}

fn square(x int) int {
	return x * x
}

const answer = $fib(12)
const combined = $fib(10) + $twice(3)
const squared = $square(5)

fn test_comptime_fn_returning_type() {
	assert sizeof(Word) == 4
	p := Packet{
		data: 5
	}
	assert sizeof(p.data) == 8
	assert typeof(p.data).name == 'u64'
}

fn test_comptime_fn_calls() {
	assert answer == 144
	assert combined == 61
	assert squared == 25
	assert $fib(10) == 55
	assert $last[int]([2, 3, 5]) == 5
	assert $last[string](['V', 'meta']) == 'meta'
}
