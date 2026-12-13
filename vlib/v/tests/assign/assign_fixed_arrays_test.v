import math.vec

type Vec4 = vec.Vec4[f32]

fn (v Vec4) to_array() [4]f32 {
	return [v.x, v.y, v.z, v.w]!
}

fn test_array_fixed_init_with_call() {
	v := Vec4{1, 2, 3, 4}
	_ := [
		v.to_array(),
	]!
	u := [
		v.to_array(),
	]!
	assert u[0][0] == f32(1)
	assert u[0][1] == f32(2)
	assert u[0][2] == f32(3)
	assert u[0][3] == f32(4)
}

fn test_assign_map_value_of_fixed_array() {
	mut m := map[string][2]f64{}

	m['A'] = [1.1, 2.2]!
	m['B'] = [0.1, 0.2]!

	mut arr := m['A']
	println(arr)
	assert '${arr}' == '[1.1, 2.2]'

	arr = m['B']
	println(arr)
	assert '${arr}' == '[0.1, 0.2]'

	arr = m['C']
	println(arr)
	assert '${arr}' == '[0.0, 0.0]'
}
