import rand

// The sample size to be used; keep cpu time less than 5 seconds
const fp_samples = 9100100
// Two sets of seeds
const fp_seeds = [[u32(2742798260), 2159764996], [u32(2135051596), 958016781]]

// Count cumulative thresholds. Most draws only reach the largest bin.
@[inline]
fn count_below(mut histo [5]int, candidate f64) {
	if candidate < 1.0 {
		histo[4]++
	}
	if candidate < 1.0e-2 {
		histo[3]++
		if candidate < 1.0e-4 {
			histo[2]++
		}
		if candidate < 1.0e-6 {
			histo[1]++
		}
		if candidate < 1.0e-9 {
			histo[0]++
		}
	}
}

fn test_f32() {
	mut histo := [5]int{}
	for seed in fp_seeds {
		rand.seed(seed)
		for _ in 0 .. fp_samples {
			count_below(mut histo, rand.f32())
		}
	}
	println(' f32  ')
	println(histo)
	assert histo[0] == 4
	assert histo[1] == 21
	assert histo[2] == 1821
	assert histo[3] == 182583
	assert histo[4] == 18200200
	histo = [5]int{}
	for seed in fp_seeds {
		rand.seed(seed)
		for _ in 0 .. fp_samples {
			count_below(mut histo, rand.f32cp())
		}
	}
	println(' f32cp')
	println(histo)
	assert histo[0] == 0
	assert histo[1] == 22
	assert histo[2] == 1829
	assert histo[3] == 142203
	assert histo[4] == 18200200
}

fn test_f64() {
	mut histo := [5]int{}
	for seed in fp_seeds {
		rand.seed(seed)
		for _ in 0 .. fp_samples {
			count_below(mut histo, rand.f64())
		}
	}
	println(' f64  ')
	println(histo)
	assert histo[0] == 0
	assert histo[1] == 25
	assert histo[2] == 1763
	assert histo[3] == 182552
	assert histo[4] == 18200200
	histo = [5]int{}
	for seed in fp_seeds {
		rand.seed(seed)
		for _ in 0 .. fp_samples {
			count_below(mut histo, rand.f64cp())
		}
	}
	println(' f64cp')
	println(histo)
	assert histo[0] == 0
	assert histo[1] == 22
	assert histo[2] == 1787
	assert histo[3] == 182160
	assert histo[4] == 18200200
}
