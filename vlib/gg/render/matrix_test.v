// vtest build: !musl? && !self_ubuntu_musl_ci? // needs X11/GL headers
module render

import math

// Values come from the same float operations in the same order as matrix.v,
// so they are compared exactly where possible and with a small tolerance for
// the trig-based rotations.
const test_eps = f32(1e-5)

fn close(a f32, b f32) bool {
	return math.abs(a - b) < test_eps
}

// project applies a matrix to a column vector, as the shaders do.
fn project(m Mat4, x f32, y f32, z f32) [4]f32 {
	return [
		m.v[0][0] * x + m.v[1][0] * y + m.v[2][0] * z + m.v[3][0],
		m.v[0][1] * x + m.v[1][1] * y + m.v[2][1] * z + m.v[3][1],
		m.v[0][2] * x + m.v[1][2] * y + m.v[2][2] * z + m.v[3][2],
		m.v[0][3] * x + m.v[1][3] * y + m.v[2][3] * z + m.v[3][3],
	]!
}

fn sample_mat4() Mat4 {
	return mat4_from_array([f32(1), 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16])
}

fn test_mat4_mul_composes_in_column_major_order() {
	a := sample_mat4()
	b := mat4_from_array([f32(16), 15, 14, 13, 12, 11, 10, 9, 8, 7, 6, 5, 4, 3, 2, 1])
	p := mat4_mul(a, b)
	for col in 0 .. 4 {
		for row in 0 .. 4 {
			mut want := f32(0)
			for k in 0 .. 4 {
				want += a.v[k][row] * b.v[col][k]
			}
			assert close(p.v[col][row], want), 'column ${col}, row ${row}'
		}
	}
	// The identity is the neutral element on both sides.
	identity := mat4_identity()
	a_values := a.to_array()
	assert mat4_mul(a, identity).to_array() == a_values
	assert mat4_mul(identity, a).to_array() == a_values
}

fn test_from_array_and_to_array_round_trip() {
	values := [f32(1), -2, 3.5, 0, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16]
	m := mat4_from_array(values)
	// The array is column-major: its first four values are the first column.
	assert m.v[0] == [f32(1), -2, 3.5, 0]!
	assert m.v[3][0] == 13
	round := m.to_array()
	for i, v in values {
		assert round[i] == v
	}
}

fn test_translate_offsets_the_translation_column() {
	mut m := mat4_identity()
	m.translate(2, -3, 4)
	assert m.v[3] == [f32(2), -3, 4, 1]!
	// A translation composes on the right: the existing columns are kept,
	// and the translation itself is rotated by them.
	mut r := mat4_identity()
	r.rotate(math.pi / 2, 0, 0, 1)
	before := r.v
	r.translate(1, 2, 3)
	assert r.v[0] == before[0]
	assert r.v[1] == before[1]
	assert r.v[2] == before[2]
	// A quarter turn about z maps (1, 2, 3) to (-2, 1, 3).
	assert close(r.v[3][0], -2)
	assert close(r.v[3][1], 1)
	assert close(r.v[3][2], 3)
	assert r.v[3][3] == 1
}

fn test_scale_scales_each_column() {
	mut m := mat4_identity()
	m.scale(2, 3, 4)
	assert m.v[0] == [f32(2), 0, 0, 0]!
	assert m.v[1] == [f32(0), 3, 0, 0]!
	assert m.v[2] == [f32(0), 0, 4, 0]!
	assert m.v[3] == [f32(0), 0, 0, 1]!
}

fn test_rotate_about_z_by_a_quarter_turn() {
	mut m := mat4_identity()
	m.rotate(math.pi / 2, 0, 0, 1)
	assert close(m.v[0][0], 0) && close(m.v[0][1], 1)
	assert close(m.v[1][0], -1) && close(m.v[1][1], 0)
	assert close(m.v[2][2], 1)
	assert m.v[3] == [f32(0), 0, 0, 1]!
	// A quarter turn twice is a half turn.
	m.rotate(math.pi / 2, 0, 0, 1)
	assert close(m.v[0][0], -1) && close(m.v[1][1], -1)
	// A degenerate axis leaves the matrix unchanged.
	before := m.v
	m.rotate(1, 0, 0, 0)
	assert m.v == before
}

fn test_ortho_maps_the_box_corners() {
	mut m := mat4_identity()
	m.ortho(0, 8, 8, 0, -1, 1)
	assert close(m.v[0][0], 0.25)
	assert close(m.v[1][1], -0.25)
	assert close(m.v[3][0], -1)
	assert close(m.v[3][1], 1)
	// x and y span [-1, 1] over the box.
	left := project(m, 0, 8, 0)
	right := project(m, 8, 0, 0)
	assert close(left[0], -1) && close(right[0], 1)
	assert close(left[1], -1) && close(right[1], 1)
	// z = 0 stays on the z = 0 plane for this symmetric near/far pair.
	assert m.v[2][2] == -1 && m.v[3][2] == 0
}

fn test_frustum_and_perspective_map_the_frustum_to_ndc() {
	mut f := mat4_identity()
	f.frustum(-1, 1, -1, 1, 1, 10)
	// Points on the near and far planes project to -1 and +1 after the
	// perspective divide, and w is the distance from the eye.
	near := project(f, 0, 0, -1)
	assert close(near[2], -1) && close(near[3], 1)
	far := project(f, 0, 0, -10)
	assert close(far[2] / far[3], 1) && close(far[3], 10)
	// x and y span [-1, 1] across the near plane.
	corner := project(f, 1, 1, -1)
	assert close(corner[0], 1) && close(corner[1], 1)
	mut p := mat4_identity()
	p.perspective(math.pi / 2, 1, 1, 10)
	near_p := project(p, 0, 0, -1)
	assert close(near_p[2] / near_p[3], -1)
	far_p := project(p, 0, 0, -10)
	assert close(far_p[2] / far_p[3], 1)
	// A 90 degree vertical field of view with aspect 1 agrees with the
	// equivalent frustum.
	assert close(p.v[0][0], f.v[0][0])
	assert close(p.v[2][2], f.v[2][2])
	assert close(p.v[3][2], f.v[3][2])
}

fn test_perspective_rejects_degenerate_parameters() {
	// A zero depth range, a zero aspect ratio and a zero field of view all
	// leave the matrix unchanged instead of dividing by zero.
	for args in [[f32(math.pi) / 2, 1, 1, 1], [f32(math.pi) / 2, 0, 1, 10], [0, 1, 1, 10]] {
		mut m := mat4_identity()
		m.perspective(args[0], args[1], args[2], args[3])
		assert m.v == mat4_identity().v
	}
}

fn test_lookat_puts_the_eye_at_the_origin() {
	eye := [f32(2), 3, 4]
	mut m := mat4_identity()
	m.lookat(eye[0], eye[1], eye[2], 0, 0, 0, 0, 1, 0)
	got := project(m, eye[0], eye[1], eye[2])
	assert close(got[0], 0) && close(got[1], 0) && close(got[2], 0)
	assert close(got[3], 1)
	// The center lies in front of the camera, on its negative z axis.
	center := project(m, 0, 0, 0)
	assert close(center[0], 0) && close(center[1], 0)
	assert center[2] < 0
}
