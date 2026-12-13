import rand

struct Histo {
mut:
	lo f64
	ct int
}

// The sample size to be used; keep cpu time less than 5 seconds
const fp_samples = 9100100
// Two sets of seeds
const fp_seeds = [[u32(2742798260), 2159764996], [u32(2135051596), 958016781]]

// count_below counts `candidate` in every bin whose bound it is below. The
// bounds ascend, so the walk starts at the largest one and stops at the first
// one the candidate is not below. It runs for every sample, so the index, which
// the loop keeps in range, is not bounds checked.
@[direct_array_access; inline]
fn count_below(mut histo []Histo, candidate f64) {
	for i := histo.len - 1; i >= 0; i-- {
		if !(candidate < histo[i].lo) {
			break
		}
		histo[i].ct++
	}
}

fn test_f32() {
	mut histo := []Histo{}
	mut candidate := f32(0.0)

	histo << Histo{1.0e-9, 0}
	histo << Histo{1.0e-6, 0}
	histo << Histo{1.0e-4, 0}
	histo << Histo{1.0e-2, 0}
	histo << Histo{1.0e00, 0}

	for seed in fp_seeds {
		rand.seed(seed)
		for _ in 0 .. fp_samples {
			candidate = rand.f32()
			count_below(mut histo, candidate)
		}
	}
	println(' f32  ')
	println(histo)
	assert histo[0].ct == 4
	assert histo[1].ct == 21
	assert histo[2].ct == 1821
	assert histo[3].ct == 182583
	assert histo[4].ct == 18200200
	for mut p in histo {
		p.ct = 0
	}
	for seed in fp_seeds {
		rand.seed(seed)
		for _ in 0 .. fp_samples {
			candidate = rand.f32cp()
			count_below(mut histo, candidate)
		}
	}
	println(' f32cp')
	println(histo)
	assert histo[0].ct == 0
	assert histo[1].ct == 22
	assert histo[2].ct == 1829
	assert histo[3].ct == 142203
	assert histo[4].ct == 18200200
}

fn test_f64() {
	mut histo := []Histo{}
	mut candidate := f64(0.0)

	histo << Histo{1.0e-9, 0}
	histo << Histo{1.0e-6, 0}
	histo << Histo{1.0e-4, 0}
	histo << Histo{1.0e-2, 0}
	histo << Histo{1.0e00, 0}

	for seed in fp_seeds {
		rand.seed(seed)
		for _ in 0 .. fp_samples {
			candidate = rand.f64()
			count_below(mut histo, candidate)
		}
	}
	println(' f64  ')
	println(histo)
	assert histo[0].ct == 0
	assert histo[1].ct == 25
	assert histo[2].ct == 1763
	assert histo[3].ct == 182552
	assert histo[4].ct == 18200200
	for mut p in histo {
		p.ct = 0
	}
	for seed in fp_seeds {
		rand.seed(seed)
		for _ in 0 .. fp_samples {
			candidate = rand.f64cp()
			count_below(mut histo, candidate)
		}
	}
	println(' f64cp')
	println(histo)
	assert histo[0].ct == 0
	assert histo[1].ct == 22
	assert histo[2].ct == 1787
	assert histo[3].ct == 182160
	assert histo[4].ct == 18200200
}
