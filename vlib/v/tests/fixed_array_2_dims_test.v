module main

struct Uniforms {
	lights [2][4]f32
}

fn r() [4]f32 {
	return [f32(1.1), 1.2, 1.3, 1.4]!
}

fn test_two_dimensional_fixed_array_init() {
	v := Uniforms{
		lights: [
			r(),
			r(),
		]!
	}
	assert v.lights[0][0] == f32(1.1)
	assert v.lights[0][1] == f32(1.2)
	assert v.lights[0][2] == f32(1.3)
	assert v.lights[0][3] == f32(1.4)
}

type Mat4 = [16]f32
type Mat14 = [1][16]f32

@[heap]
struct GameObject {
mut:
	transform  Mat4
	transform2 Mat14
}

@[heap]
struct Ship {
	GameObject
}

fn Ship.new() &Ship {
	mut ship := &Ship{}
	return ship
}

fn (mut ship Ship) clone() &Ship {
	return &Ship{
		...ship
	}
}

fn test_clone_embedded_two_dimensional_fixed_array() {
	mut v1 := Ship.new()
	v1.transform[0] = 1.0
	v1.transform[15] = 2.0
	v1.transform2[0][0] = 1.0
	v1.transform2[0][15] = 2.0
	mut v2 := v1.clone()
	eprintln('v1=${v1.transform}\nv2=${v2.transform}')
	assert v1.transform == v2.transform
	assert v1.transform2 == v2.transform2
	assert v1.transform[0] == 1.0
	assert v2.transform[0] == 1.0
	assert v1.transform[15] == 2.0
	assert v2.transform[15] == 2.0

	assert v1.transform2[0][0] == 1.0
	assert v2.transform2[0][0] == 1.0
	assert v1.transform2[0][15] == 2.0
	assert v2.transform2[0][15] == 2.0
}
