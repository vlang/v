import rand

fn test_rand_bytes() {
	mut previous := ''
	mut differences := 0
	for i in 0 .. 100 {
		x := rand.bytes(i)!.hex()
		assert x.len == i * 2
		start := x#[0..8]
		if i > 1 && start != previous {
			differences++
		}
		previous = start
	}
	assert differences > 95 // normally around 98
	dump(differences)
}

fn test_prng_rand_bytes() {
	mut previous := ''
	mut differences := 0
	mut rng := rand.get_current_rng()
	for i in 0 .. 100 {
		x := rng.bytes(i)!.hex()
		assert x.len == i * 2
		start := x#[0..8]
		if i > 1 && start != previous {
			differences++
		}
		previous = start
	}
	assert differences > 95 // normally around 98
	dump(differences)
}

fn rand_read_range_is_zero(buf []u8, start int, end int) bool {
	for i in start .. end {
		if buf[i] != 0 {
			return false
		}
	}
	return true
}

fn test_rand_read() {
	max := 50
	mut a := []u8{len: max}
	mut differences := 0
	for j in 1 .. max {
		for k in j + 1 .. max {
			for i in 0 .. max {
				a[i] = 0
			}
			assert rand_read_range_is_zero(a, j, k)
			for _ in 0 .. 10 {
				rand.read(mut a[j..k])
				assert rand_read_range_is_zero(a, 0, j)
				assert rand_read_range_is_zero(a, k, a.len)
				if !rand_read_range_is_zero(a, j, k) {
					differences++
				}
			}
		}
	}
	dump(differences)
	assert differences > 11700 // normally around 11758
}

fn test_prng_rand_read() {
	max := 50
	mut a := []u8{len: max}
	mut differences := 0
	mut rng := rand.get_current_rng()
	for j in 1 .. max {
		for k in j + 1 .. max {
			for i in 0 .. max {
				a[i] = 0
			}
			assert rand_read_range_is_zero(a, j, k)
			for _ in 0 .. 10 {
				rng.read(mut a[j..k])
				assert rand_read_range_is_zero(a, 0, j)
				assert rand_read_range_is_zero(a, k, a.len)
				if !rand_read_range_is_zero(a, j, k) {
					differences++
				}
			}
		}
	}
	dump(differences)
	assert differences > 11700 // normally around 11758
}
