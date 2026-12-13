struct Issue33349Jwter[S, V] {
mut:
	sign_key   S
	verify_key V
}

fn (mut j Issue33349Jwter[S, V]) sign[T](claims T, sign_key S) !T {
	j.sign_key = sign_key
	return claims
}

fn test_generic_method_argument_is_independent_of_receiver_arguments() {
	mut j := Issue33349Jwter[[]u8, []u8]{
		sign_key:   [u8(1)]
		verify_key: [u8(2)]
	}
	claims := {
		'sub': 'alice'
	}
	inferred := j.sign(claims, [u8(3)]) or { panic(err) }
	assert inferred == claims
	assert j.sign_key == [u8(3)]
	explicit := j.sign[map[string]string](claims, [u8(4)]) or { panic(err) }
	assert explicit == claims
	assert j.sign_key == [u8(4)]
	assert j.verify_key == [u8(2)]
}

fn test_generic_method_with_distinct_receiver_types() {
	mut j := Issue33349Jwter[[]u8, string]{
		sign_key:   [u8(1)]
		verify_key: 'verify'
	}
	claims := {
		'count': 42
	}
	result := j.sign(claims, [u8(5)]) or { panic(err) }
	assert result['count'] == 42
	assert j.sign_key == [u8(5)]
	assert j.verify_key == 'verify'
}
