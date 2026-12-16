import math
import rand

// The sample size to be used
const count = 2000
// Accepted error is within 5% of the actual values.
const dist_tolerance = 0.05
// The seeds used (for reproducible testing)
const dist_seeds = [[u32(0x24ffff), 0xabcd], [u32(0x141024), 0x42851], [u32(0x1452), 0x90cd]]

fn test_bernoulli() {
	ps := [0.0, 0.1, 1.0 / 3.0, 0.5, 0.8, 17.0 / 18.0, 1.0]!

	for seed in dist_seeds {
		rand.seed(seed)
		for p in ps {
			mut successes := 0
			for _ in 0 .. count {
				if rand.bernoulli(p) or { false } {
					successes++
				}
			}
			assert math.abs(f64(successes) / count - p) < dist_tolerance
		}
	}
}

fn test_binomial() {
	ns := [100, 200, 1000]!
	ps := [0.0, 0.5, 0.95, 1.0]!

	for seed in dist_seeds {
		rand.seed(seed)
		for n in ns {
			for p in ps {
				np := n * p
				npq := np * (1 - p)

				mut sum := 0
				mut var := 0.0
				for _ in 0 .. count {
					x := rand.binomial(n, p) or { 0 }
					sum += x
					dist := (x - np)
					var += dist * dist
				}

				assert math.abs(f64(sum / count) - np) / n < dist_tolerance
				assert math.abs(f64(var / count) - npq) / n < dist_tolerance
			}
		}
	}
}

fn test_normal_pair() {
	mus := [0, 10, 100, -40]!
	sigmas := [1, 2, 40, 5]!
	total := 2 * count

	for seed in dist_seeds {
		rand.seed(seed)
		for mu in mus {
			for sigma in sigmas {
				mut sum := 0.0
				mut var := 0.0
				for _ in 0 .. count {
					x, y := rand.normal_pair(mu: mu, sigma: sigma) or { 0.0, 0.0 }
					sum += x + y
					dist_x := x - mu
					dist_y := y - mu
					var += dist_x * dist_x
					var += dist_y * dist_y
				}

				variance := sigma * sigma
				assert math.abs(f64(sum / total) - mu) / sigma < 1
				assert math.abs(f64(var / total) - variance) / variance < 2 * dist_tolerance
			}
		}
	}
}

fn test_normal() {
	mus := [0, 10, 100, -40, 20]!
	sigmas := [1, 2, 5]!

	for seed in dist_seeds {
		rand.seed(seed)
		for mu in mus {
			for sigma in sigmas {
				mut sum := 0.0
				mut var := 0.0
				for _ in 0 .. count {
					x := rand.normal(mu: mu, sigma: sigma) or { 0.0 }
					sum += x
					dist := x - mu
					var += dist * dist
				}

				variance := sigma * sigma
				assert math.abs(f64(sum / count) - mu) / sigma < 1
				assert math.abs(f64(var / count) - variance) / variance < 2 * dist_tolerance
			}
		}
	}
}

fn test_exponential() {
	lambdas := [1.0, 10, 1 / 20.0, 1 / 10000.0, 1 / 524.0, 200]!

	for seed in dist_seeds {
		rand.seed(seed)
		for lambda in lambdas {
			mu := 1 / lambda
			variance := mu * mu
			mut sum := 0.0
			mut var := 0.0
			for _ in 0 .. count {
				x := rand.exponential(lambda)
				sum += x
				dist := x - mu
				var += dist * dist
			}

			assert math.abs((f64(sum / count) - mu) / mu) < dist_tolerance
			assert math.abs((f64(var / count) - variance) / variance) < 2 * dist_tolerance
		}
	}
}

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
