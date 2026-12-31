// The local of a closure has the type of the closure in each instance, not the type it returns.
fn twice[T](value T) []T {
	pair := fn [T](x T) []T {
		return [x, x]
	}
	return pair[T](value)
}

fn named[T](value T) map[string]T {
	one := fn [T](x T) map[string]T {
		return {
			'a': x
		}
	}
	return one[T](value)
}

fn fixed[T](value T) [2]T {
	pair := fn [T](x T) [2]T {
		return [x, x]!
	}
	return pair[T](value)
}

fn with_last[T](value T, last T) []T {
	add := fn [last] [T](x T) []T {
		return [x, last]
	}
	return add[T](value)
}

fn maybe[T](value T, ok bool) ?[]T {
	pair := fn [T](x T, ok bool) ?[]T {
		return if ok { [x, x] } else { none }
	}
	return pair[T](value, ok)
}

fn apply[A, B](f fn (A) B, value A) B {
	return f(value)
}

fn passed[T](value T) []T {
	pair := fn [T](x T) []T {
		return [x, x]
	}
	return apply(pair, value)
}

fn test_call_with_type_arguments() {
	assert twice(1) == [1, 1]
	assert twice('a') == ['a', 'a']
	assert named(1) == {
		'a': 1
	}
	assert named('b') == {
		'a': 'b'
	}
	assert fixed(2) == [2, 2]!
	assert with_last(1, 7) == [1, 7]
	assert with_last('a', 'b') == ['a', 'b']
}

fn test_the_closure_returns_an_option() {
	assert maybe(2, true) or { [] } == [2, 2]
	assert maybe(2, false) or { [9] } == [9]
}

fn test_the_closure_is_an_argument() {
	assert passed(3) == [3, 3]
	assert passed('c') == ['c', 'c']
}
