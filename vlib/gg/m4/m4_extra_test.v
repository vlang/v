import gg.m4

fn test_matrix_translate_offsets_the_last_row() {
	m := m4.unit_m4().translate(m4.vec4(1, 2, 3, 1))
	unsafe {
		assert m.get_row(3) == m4.vec4(1, 2, 3, 1)
		// Translating again adds to the existing row instead of replacing it.
		twice := m.translate(m4.vec4(4, 5, 6, 0))
		assert twice.get_row(3) == m4.vec4(5, 7, 9, 1)
		// The translation only touches the last row.
		for row in 0 .. 3 {
			assert twice.get_row(row) == m4.unit_m4().get_row(row)
		}
	}
}

fn test_ortho_depth_maps_near_and_far_to_ndc() {
	m := m4.ortho(0, 100, 0, 50, 0, 1)
	// The box corners are the NDC corners; the depth runs from -1 to +1.
	assert m4.mul_vec(m, m4.vec4(0, 0, 0, 1)).is_equal(m4.vec4(-1, -1, -1, 1))
	assert m4.mul_vec(m, m4.vec4(100, 50, 1, 1)).is_equal(m4.vec4(1, 1, 1, 1))
	// The center of the box projects to the center of the depth range.
	assert m4.mul_vec(m, m4.vec4(50, 25, 0.5, 1)).is_equal(m4.vec4(0, 0, 0, 1))
}

fn test_singular_matrix_inverse_is_zero() {
	// A zero matrix has no inverse; the zero determinant must not divide.
	inv := m4.zero_m4().inverse()
	assert inv.is_equal(m4.zero_m4())
	assert inv.sum_all() == 0
}

fn test_matrix_set_f_writes_the_column_major_slot() {
	mut m := m4.zero_m4()
	// set_f takes (column, row), while the flat array stores rows in groups
	// of four.
	m.set_f(2, 1, 7.5)
	assert m.get_e(1 * 4 + 2) == 7.5
	assert m.get_f(2, 1) == 7.5
	m.set_f(0, 3, -2)
	assert m.get_e(12) == -2
	assert m.sum_all() == 5.5
}

fn test_vec4_copy_fills_every_element() {
	mut v := m4.zero_v4()
	v.copy(3)
	assert v == m4.set_v4(3)
	// copy replaces the old contents, it does not add to them.
	v.copy(-1)
	assert v == m4.set_v4(-1)
}
