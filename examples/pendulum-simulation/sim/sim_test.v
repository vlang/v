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

fn worker_vectors_approximately_equal(a Vector3D, b Vector3D) bool {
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
	assert worker_vectors_approximately_equal(result.state.position, expected.state.position)
	assert worker_vectors_approximately_equal(result.state.velocity, expected.state.velocity)
	assert worker_vectors_approximately_equal(result.state.accel, expected.state.accel)
	assert math.abs(result.magnet1_distance - expected.magnet1_distance) < 1e-9
	assert math.abs(result.magnet2_distance - expected.magnet2_distance) < 1e-9
	assert math.abs(result.magnet3_distance - expected.magnet3_distance) < 1e-9
}

pub fn test_satisfy_rope_constraint() {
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
