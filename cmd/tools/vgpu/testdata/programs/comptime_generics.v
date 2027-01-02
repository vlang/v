fn magnitude[T](a T) T {
	return if a < 0 { -a } else { a }
}

fn least[T](a T, b T) T {
	return if a < b { a } else { b }
}

fn last[T](n int, a []T) T {
	return a[n]
}

fn size[T](m map[string]T) int {
	return m.len
}

fn inner[T](a T) T {
	return a + a
}

// An inferred call in a generic function uses the type of the instance.
fn outer[T](a T) T {
	return inner(a) + inner[T](a)
}

fn kind[T](_ T) string {
	$if T is $int {
		return 'int'
	} $else $if T is $float {
		return 'float'
	} $else $if T is string {
		return 'string'
	} $else {
		return 'other'
	}
}

fn say[T](a T) {
	println('${a}')
}

// The body is invalid for strings, which no call uses.
fn negate[T](a T) T {
	return -a
}

fn main() {
	println(magnitude(-5))
	println(magnitude(i64(-7)))
	println(magnitude(f64(-2.5)))
	x := f32(-1.5)
	println(magnitude(x))
	println(magnitude[int](-3))
	println(least(5, 3))
	a := u64(8)
	println(least(a, u64(3)))
	println(least('b', 'a'))
	n := 4
	println(least(n, 9))
	println(last(0, [1, 2]))
	println(last(1, ['x', 'y']))
	mut m := map[string]string{}
	m['a'] = 'b'
	m['c'] = 'd'
	println(size(m))
	println(outer(4))
	println(outer('q'))
	println(kind(4))
	println(kind(2.5))
	println(kind('s'))
	println(kind(true))
	println(kind(u8(1)))
	say(1)
	say('a')
	println(negate(4))
}
