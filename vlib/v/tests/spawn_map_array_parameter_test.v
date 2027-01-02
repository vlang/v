fn test_spawn_map_array_parameter() {
	files := {
		'portal': [u8(4), 5]
	}
	ready := chan int{cap: 1}
	spawn fn (files map[string][]u8, ready chan int) {
		ready <- files['portal'].len
	}(files, ready)
	assert <-ready == 2
}
