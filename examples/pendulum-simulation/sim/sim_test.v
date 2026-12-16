module sim

import math

const sim_test_mock_params = SimParams{
	rope_length:     0.25
	bearing_mass:    0.03
	magnet_spacing:  0.05
	magnet_height:   0.03
	magnet_strength: 10
	gravity:         4.9
}
const sim_test_mock_state = SimState{
	position: vector(
		x: -0.016957230930171364
		y: -0.02937078552673521
		z: 0.002311063475327252
	)
	velocity: vector(
		x: -7.251158929833104
		y: -12.559375680227724
		z: -105.91539687686381
	)
	accel:    vector(
		x: -8.337034766251843e-11
		y: -2.842170943040401e-10
		z: 1.2126596023639044e-10
	)
}

const magnet2_angle = 2.0 * math.pi / 3.0

fn vectors_approximately_equal(a Vector3D, b Vector3D) bool {
	return math.abs(a.x - b.x) < 1e-9 && math.abs(a.y - b.y) < 1e-9 && math.abs(a.z - b.z) < 1e-9
}

fn test_compute_result() {
	request := SimRequest{
		id:     0
		params: sim_test_mock_params
		state:  sim_test_mock_state
	}
	expected_state := SimState{
		position: vector(
			x: -0.01695723093017135
			y: -0.029370785526735183
			z: 0.002311063475327252
		)
		velocity: vector(
			x: -7.251158929831753
			y: -12.55937568022536
			z: -105.91539687684447
		)
		accel:    vector(
			x: -1.1368683772161603e-11
			y: -1.5916157281026244e-10
			z: 0
		)
	}
	expected := &SimResult{
		state:            expected_state
		id:               0
		magnet1_distance: 0.07993696666249225
		magnet2_distance: 0.07993696666249224
		magnet3_distance: 0.03609361938278008
	}
	result := compute_result(request)
	assert result.id == expected.id
	assert vectors_approximately_equal(result.state.position, expected.state.position)
	assert vectors_approximately_equal(result.state.velocity, expected.state.velocity)
	assert vectors_approximately_equal(result.state.accel, expected.state.accel)
	assert math.abs(result.magnet1_distance - expected.magnet1_distance) < 1e-9
	assert math.abs(result.magnet2_distance - expected.magnet2_distance) < 1e-9
	assert math.abs(result.magnet3_distance - expected.magnet3_distance) < 1e-9
}

pub fn test_satisfy_rope_constraint() {
	mut stretched := SimState{
		position: vector(x: 0.5, z: 0.25)
	}
	stretched.satisfy_rope_constraint(sim_test_mock_params)
	assert stretched.position == vector(x: 0.25, z: 0.25)

	mut state := SimState{
		...sim_test_mock_state
	}

	state.satisfy_rope_constraint(sim_test_mock_params)
	assert state.position.x == -0.016957230930171364
	assert state.position.y == -0.02937078552673521
	assert state.position.z == 0.002311063475327252
	assert state.velocity.x == -7.251158929833104
	assert state.velocity.y == -12.559375680227724
	assert state.velocity.z == -105.91539687686381
	assert state.accel.x == -8.337034766251843e-11
	assert state.accel.y == -2.842170943040401e-10
	assert state.accel.z == 1.2126596023639044e-10
}

pub fn test_increment() {
	mut state := SimState{
		...sim_test_mock_state
	}

	delta_t := 0.0005
	state.increment(delta_t, sim_test_mock_params)
	assert state.position.x == -0.016957230930171364
	assert state.position.y == -0.02937078552673524
	assert state.position.z == 0.0023110634753272796
	assert state.velocity.x == -7.251158929833047
	assert state.velocity.y == -12.559375680227637
	assert state.velocity.z == -105.9153968768638
	assert state.accel.x == 1.1368683772161604e-10
	assert state.accel.y == 1.7431981783981126e-10
	assert state.accel.z == 3.031649005909761e-11
}

pub fn test_get_rope_vector() {
	result := sim_test_mock_params.get_rope_vector(sim_test_mock_state)
	expected := vector(
		x: -0.016957230930171364
		y: -0.02937078552673521
		z: -0.24768893652467275
	)
	assert vectors_approximately_equal(result, expected)
}

pub fn test_get_forces_sum() {
	// With a horizontal rope and no magnets, gravity is entirely tangential.
	params := SimParams{
		rope_length:     1
		bearing_mass:    2
		gravity:         3
		magnet_strength: 0
	}
	state := SimState{ position: vector(x: 1, z: 1) }
	assert params.get_forces_sum(state) == vector(z: -6)

	result := sim_test_mock_params.get_forces_sum(sim_test_mock_state)
	expected := vector(
		x: 3.410605131648481e-12
		y: 5.229594535194337e-12
		z: 9.094947017729282e-13
	)
	assert vectors_approximately_equal(result, expected)
}

pub fn test_get_grav_force() {
	result := sim_test_mock_params.get_grav_force(sim_test_mock_state)
	expected := vector(
		z: -0.147
	)
	assert vectors_approximately_equal(result, expected)
}

pub fn test_get_magnet_position() {
	result := sim_test_mock_params.get_magnet_position(magnet2_angle)
	expected := vector(
		x: -0.02499999999999999
		y: 0.04330127018922194
		z: -0.03
	)
	assert vectors_approximately_equal(result, expected)
}

pub fn test_get_magnet_force() {
	result := sim_test_mock_params.get_magnet_force(magnet2_angle,
		sim_test_mock_state)
	expected := vector(
		x: -157.4572297692556
		y: 1422.736432604726
		z: -632.5695169850264
	)
	assert vectors_approximately_equal(result, expected)
}

pub fn test_get_magnet_dist() {
	result := sim_test_mock_params.get_magnet_dist(magnet2_angle,
		sim_test_mock_state)
	expected := 0.07993696666249227
	assert math.abs(result - expected) < 1e-9
}

pub fn test_get_magnet1_force() {
	result := sim_test_mock_params.get_magnet1_force(sim_test_mock_state)
	expected := vector(
		x: 1310.8545084099674
		y: 575.0062553126633
		z: -632.5695169850262
	)
	assert vectors_approximately_equal(result, expected)
}

pub fn test_get_magnet2_force() {
	result := sim_test_mock_params.get_magnet2_force(sim_test_mock_state)
	expected := vector(
		x: -157.4572297692556
		y: 1422.736432604726
		z: -632.5695169850264
	)
	assert vectors_approximately_equal(result, expected)
}

pub fn test_get_magnet3_force() {
	result := sim_test_mock_params.get_magnet3_force(sim_test_mock_state)
	expected := vector(
		x: -1710.46541088048
		y: -2962.612996234165
		z: -6871.632889552589
	)
	assert vectors_approximately_equal(result, expected)
}

pub fn test_get_tension_force() {
	// A vertical rope cancels only the vertical component of the load.
	load := vector(x: 3, y: -4, z: -5)
	assert sim_test_mock_params.get_tension_force(SimState{}, load) == vector(z: 5)

	result := sim_test_mock_params.get_tension_force(sim_test_mock_state, vector(
		x: 0.0
		y: 0.0
		z: 0.0
	))
	expected := vector(x: 0.0, y: 0.0, z: 0.0)
	assert vectors_approximately_equal(result, expected)
}

fn test_add() {
	assert vector(x: 1, y: 2, z: 3) + vector(x: -1, y: 4, z: 5) == vector(y: 6, z: 8)

	v := sim_test_mock_state.position
	result := v + v
	expected := vector(
		x: -0.03391446186034273
		y: -0.05874157105347042
		z: 0.004622126950654504
	)
	assert result == expected
}

// Fused multiply-add rounds the self-dot product one ULP higher for this
// position. Its square root also differs by one ULP.
const squared_lengths = [0.0011555317376636305, 0.0011555317376636307]

fn test_dot() {
	assert vector(x: 1, y: 2, z: 3) * vector(x: 4, y: 5, z: -6) == -4

	v := sim_test_mock_state.position
	result := v * v
	assert result in squared_lengths
}

fn test_scale() {
	assert vector(x: 2, y: -4, z: 6).scale(-0.5) == vector(x: -1, y: 2, z: -3)

	v := sim_test_mock_state.position
	result := v.scale(2.0)
	expected := vector(
		x: -0.03391446186034273
		y: -0.05874157105347042
		z: 0.004622126950654504
	)
	assert result == expected
}

fn test_norm_squared() {
	v := sim_test_mock_state.position
	result := v.norm_squared()
	assert result in squared_lengths
}

fn test_norm() {
	v := sim_test_mock_state.position
	result := v.norm()
	assert result in [0.033993113091678295, 0.0339931130916783]
}
