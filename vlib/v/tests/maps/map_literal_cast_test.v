const const_u8_map = map[string]u8({
	'a': 1
	'b': 255
})

const const_f64_map = map[string]f64({
	'a': 1
})

type MyMap = map[string]int
type MyIntMap = map[int]string
type MyU8Map = map[string]u8
type MySum = int | map[string]int
type Val = int | string

interface EmptyIface {}

interface HasLen {
	get_len() int
}

fn (m MyMap) get_len() int {
	return m.len
}

fn make_map[T]() T {
	return T({})
}

fn to_map[K, V]() map[K]V {
	return map[K]V({})
}

fn comptime_guarded[T](x T) int {
	$if T is int {
		return int(x)
	}
	return 0
}

fn test_valid_map_literal_casts() {
	assert const_u8_map['a'] == u8(1)
	assert const_u8_map['b'] == u8(255)
	assert const_f64_map['a'] == 1.0

	mut m1 := map[int]string({})
	m1[42] = 'hi'
	assert m1[42] == 'hi'

	mut m2 := map[string]u8({
		'a': 1
		'b': 255
	})
	m2['c'] = u8(42)
	assert m2['a'] == u8(1)
	assert m2['b'] == u8(255)
	assert m2['c'] == u8(42)

	m_f64 := map[string]f64({
		'a': 1
	})
	assert m_f64['a'] == 1.0

	m_f32 := map[string]f32({
		'a': 1
	})
	assert m_f32['a'] == f32(1.0)

	m_k := map[u8]int({
		1: 10
		2: 20
	})
	assert m_k[u8(1)] == 10
	assert m_k[u8(2)] == 20

	m_sum := map[string]Val({
		'a': 1
		'b': 'hi'
	})
	v1 := m_sum['a'] or { Val(0) }
	v2 := m_sum['b'] or { Val(0) }
	assert v1 is int
	assert v2 is string

	m3 := ?map[int]string({})
	mut m3u := (m3 or { panic('none') }).clone()
	m3u[7] = 'seven'
	assert m3u[7] == 'seven'

	m_opt_f64 := ?map[string]f64(({
		'a': 1
	}))
	assert (m_opt_f64 or { panic('none') })['a'] == 1.0

	mut m4 := MyMap({})
	m4['x'] = 10
	assert m4['x'] == 10
	assert '${MyMap({})}' == 'MyMap({})'
	assert '${MyMap({
		'a': 1
	})}' == "MyMap({'a': 1})"

	mut m5 := MyIntMap({})
	m5[99] = 'ninety-nine'
	assert m5[99] == 'ninety-nine'

	m6 := MyU8Map({
		'k': 7
	})
	assert m6['k'] == u8(7)

	s1 := MySum({})
	assert s1 is map[string]int

	s2 := ?MySum({})
	assert (s2 or { panic('none') }) is map[string]int

	e1 := EmptyIface({})
	assert e1 is map[string]int

	e2 := ?EmptyIface({})
	assert (e2 or { panic('none') }) is map[string]int

	h1 := HasLen(MyMap({
		'a': 7
	}))
	assert h1.get_len() == 1

	h2 := ?HasLen(MyMap({
		'a': 7
	}))
	assert (h2 or { panic('none') }).get_len() == 1

	mut g1 := make_map[map[string]int]()
	g1['a'] = 1
	assert g1['a'] == 1

	mut g2 := make_map[map[int]string]()
	g2[1] = 'a'
	assert g2[1] == 'a'

	mut g3 := make_map[MyIntMap]()
	g3[2] = 'b'
	assert g3[2] == 'b'

	mut g4 := to_map[int, string]()
	g4[3] = 'c'
	assert g4[3] == 'c'

	assert comptime_guarded({
		'a': 1
	}) == 0
	assert comptime_guarded(42) == 42
}
