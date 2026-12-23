import time
import rand
import rand.config
import math

fn validate_separators(uuid string) {
	assert uuid[8] == `-`
	assert uuid[13] == `-`
	assert uuid[18] == `-`
	assert uuid[23] == `-`
	assert uuid.len == 36
}

// uuid_v4:
fn test_rand_uuid_v4() {
	uuid1 := rand.uuid_v4()
	uuid2 := rand.uuid_v4()
	uuid3 := rand.uuid_v4()
	validate_separators(uuid1)
	validate_separators(uuid2)
	validate_separators(uuid3)
	assert uuid1 != uuid2
	assert uuid1 != uuid3
	assert uuid2 != uuid3
	for i in 0 .. 1000 {
		x := rand.uuid_v4()
		// check the version field is always 4:
		assert x[14] == `4`
		// and the clock_seq_hi_and_reserved field is valid too:
		assert x[19] in [`8`, `9`, `a`, `b`]
		validate_separators(x)
	}
}

// uuid_v7:
fn test_rand_uuid_v7() {
	uuid1 := rand.uuid_v7()
	uuid2 := rand.uuid_v7()
	uuid3 := rand.uuid_v7()
	validate_separators(uuid1)
	validate_separators(uuid2)
	validate_separators(uuid3)
	assert uuid1 != uuid2
	assert uuid1 != uuid3
	assert uuid2 != uuid3
	for i in 0 .. 1000 {
		x := rand.uuid_v7()
		// check the version field is always 7:
		assert x[14] == `7`
		// and variant field is always 0b10:
		assert x[19] in [`8`, `9`, `a`, `b`]
		validate_separators(x)
	}
}

// uuid_v7_session:
fn test_rand_uuid_v7_session() {
	mut u := rand.new_uuid_v7_session()
	uuid1 := u.next()
	uuid2 := u.next()
	uuid3 := u.next()
	assert uuid1 != uuid2
	assert uuid1 != uuid3
	assert uuid2 != uuid3
	assert uuid1.len == 36
	assert uuid2.len == 36
	assert uuid3.len == 36
	mut prev_counter := `3`
	for i in 0 .. 1000 {
		x := u.next()
		// check the version field is always 7:
		assert x[14] == `7`
		// and variant field is always 0b10:
		assert x[19] in [`8`, `9`, `a`, `b`]

		// verify counter increase
		assert ('0x' + x[15..18]).u64() & 0x3f == u64((i + 3) & 0x3f)
		assert x[17] == prev_counter
		if prev_counter == `9` {
			prev_counter = `a`
		} else if prev_counter == `f` {
			prev_counter = `0`
		} else {
			prev_counter++
		}
	}
}

// unix_ts_ms is the 48-bit millisecond field of the UUIDv7 `uuid`.
fn unix_ts_ms(uuid string) i64 {
	return i64(('0x' + uuid.replace('-', '')[..12]).u64())
}

fn test_rand_uuid_v7_timestamps_are_unix_milliseconds() {
	mut session := rand.new_uuid_v7_session()
	before := time.now().unix_milli()
	from_session := session.next()
	plain := rand.uuid_v7()
	after := time.now().unix_milli()
	for uuid in [from_session, plain] {
		ms := unix_ts_ms(uuid)
		assert ms >= before && ms <= after, '${uuid}: ${ms} is not in [${before}, ${after}]'
	}
}

// ulids:
fn test_ulids_are_unique() {
	ulid1 := rand.ulid()
	ulid2 := rand.ulid()
	ulid3 := rand.ulid()
	assert ulid1.len == 26
	assert ulid2.len == 26
	assert ulid3.len == 26
	assert ulid1 != ulid2
	assert ulid1 != ulid3
	assert ulid2 != ulid3
}

fn test_ulids_max_start_character_is_ok() {
	ulid1 := rand.ulid()
	// the largest valid ULID encoded in Base32 is 7ZZZZZZZZZZZZZZZZZZZZZZZZZ
	assert (int(ulid1[0]) - 48) <= 7
}

fn test_ulids_generated_in_the_same_millisecond_have_the_same_prefix() {
	t := u64(time.utc().unix_milli())
	mut ulid1 := ''
	mut ulid2 := ''
	mut ulid3 := ''
	ulid1 = rand.ulid_at_millisecond(t)
	ulid2 = rand.ulid_at_millisecond(t)
	ulid3 = rand.ulid_at_millisecond(t)
	ulid1_prefix := ulid1[0..10]
	ulid2_prefix := ulid2[0..10]
	ulid3_prefix := ulid3[0..10]
	assert ulid1_prefix == ulid2_prefix
	assert ulid1_prefix == ulid3_prefix
}

fn test_ulids_should_be_lexicographically_ordered_when_not_in_same_millisecond() {
	// Cross a base32 digit boundary at consecutive millisecond timestamps.
	ulid1 := rand.ulid_at_millisecond(31)
	ulid2 := rand.ulid_at_millisecond(32)
	ulid3 := rand.ulid_at_millisecond(33)
	mut all := [ulid3, ulid2, ulid1]
	// eprintln('all before: ${all}')
	all.sort()
	// eprintln('all  after: ${all}')
	s1 := all[0]
	s2 := all[1]
	s3 := all[2]
	assert s1 == ulid1
	assert s2 == ulid2
	assert s3 == ulid3
}

const seed_pair = [u32(0x1234_5678), 0x9abc_def0]

fn identifiers_after_seeding() []string {
	rand.seed(seed_pair)
	mut session := rand.new_uuid_v7_session()
	// Leave out the timestamps, which differ between two calls anyway.
	return [rand.uuid_v4(), rand.uuid_v7()[19..], session.next()[19..], rand.ulid()[10..],
		rand.ulid_at_millisecond(1)]
}

fn test_identifiers_do_not_depend_on_the_seed_of_the_default_generator() {
	first := identifiers_after_seeding()
	second := identifiers_after_seeding()
	for i, id in first {
		assert id != second[i]
	}
}

fn test_ulids_of_a_seeded_generator_are_reproducible() {
	mut rng := rand.new_default(seed_: seed_pair)
	assert rng.ulid_at_millisecond(1_700_000_000_000) == '01HF7YAT0075K88S49ZRKB4BHP'
	assert rng.ulid_at_millisecond(1_700_000_000_000) == '01HF7YAT00Z5CH6WD1M6E48HA6'
}

fn generate_identifiers(count int) []string {
	mut ids := []string{cap: 3 * count}
	for _ in 0 .. count {
		ids << rand.uuid_v4()
		ids << rand.uuid_v7()
		ids << rand.ulid()
	}
	return ids
}

fn test_identifiers_are_unique_across_threads() {
	mut threads := []thread []string{}
	for _ in 0 .. 8 {
		threads << spawn generate_identifiers(2000)
	}
	mut seen := map[string]bool{}
	for ids in threads.wait() {
		for id in ids {
			assert id !in seen, 'duplicate identifier ${id}'
			seen[id] = true
		}
	}
	assert seen.len == 8 * 3 * 2000
}

fn test_new_default_with_an_explicit_seed_is_reproducible() {
	seeded := config.PRNGConfigStruct{
		seed_: seed_pair
	}
	mut first := rand.new_default(seeded)
	mut second := rand.new_default(seeded)
	assert first.u32() == second.u32()
	assert first.u32() == second.u32()
	assert first.u32() == second.u32()
}

fn test_new_default_with_distinct_seeds_diverge() {
	mut a := rand.new_default(config.PRNGConfigStruct{ seed_: [u32(1), 0] })
	mut b := rand.new_default(config.PRNGConfigStruct{ seed_: [u32(2), 0] })
	assert a.u32() != b.u32()
}

fn test_new_default_without_a_seed_uses_the_clock() {
	clock_seeded := config.PRNGConfigStruct{}
	assert clock_seeded.seed_.len == 0
	mut rng := rand.new_default(clock_seeded)
	// The seed comes from the clock, so only the shape of the output is
	// checkable.
	assert rng.block_size() > 0
	bytes := rng.bytes(16) or { panic(err) }
	assert bytes.len == 16
}

fn test_set_rng_makes_new_default_the_default_generator() {
	old := rand.get_current_rng()
	mut custom := rand.new_default(config.PRNGConfigStruct{ seed_: seed_pair })
	rand.set_rng(custom)
	rand.seed(seed_pair)
	from_module := rand.u32()
	rand.set_rng(old)
	rand.seed(seed_pair)
	restored := rand.u32()
	assert from_module == restored
}

@[manualfree]
fn test_new_default_borrows_an_explicit_heap_seed() {
	mut seed_data := []u32{len: 2}
	seed_data[0] = seed_pair[0]
	seed_data[1] = seed_pair[1]
	seeded := config.PRNGConfigStruct{
		seed_: seed_data
	}
	mut first := rand.new_default(seeded)
	mut second := rand.new_default(seeded)
	mut expected := rand.new_default(config.PRNGConfigStruct{ seed_: seed_pair })
	// Each RNG copied the values; the caller can change and release its seed storage.
	seed_data[0] = 0
	seed_data[1] = 0
	unsafe { seed_data.free() }
	for _ in 0 .. 8 {
		value := expected.u32()
		assert first.u32() == value
		assert second.u32() == value
	}
}

fn test_new_default_accepts_an_explicit_empty_seed() {
	mut rng := rand.new_default(config.PRNGConfigStruct{ seed_: []u32{} })
	assert rng.block_size() > 0
	assert rng.bytes(16)!.len == 16
}

// These cover the validation surface of the module level API: every function
// that takes a bound has to refuse a bound that would make its result
// meaningless, and the refusal has to be an error rather than a panic.
// `assert_error` is strict in both directions: a missing error is a failure.

fn assert_error(expected string, f fn () !) {
	f() or {
		assert err.msg() == expected
		return
	}
	assert false, 'expected an error, but the call succeeded'
}

fn test_bytes_rejects_a_negative_count() {
	assert_error('can not read < 0 random bytes', fn () ! {
		rand.bytes(-1)!
	})
}

fn test_bytes_zero_returns_an_empty_buffer() {
	empty := rand.bytes(0) or { panic(err) }
	assert empty.len == 0
}

fn test_intn_rejects_a_non_positive_max() {
	limit := 'max has to be positive.'
	assert_error(limit, fn () ! {
		rand.intn(0)!
	})
	assert_error(limit, fn () ! {
		rand.intn(-3)!
	})
	assert_error(limit, fn () ! {
		rand.i32n(0)!
	})
	assert_error(limit, fn () ! {
		rand.i64n(0)!
	})
}

fn test_u32n_and_u64n_reject_a_zero_max() {
	limit := 'max must be positive integer'
	assert_error(limit, fn () ! {
		rand.u32n(0)!
	})
	assert_error(limit, fn () ! {
		rand.u64n(0)!
	})
}

fn test_integer_range_functions_reject_an_empty_or_inverted_range() {
	limit := 'max must be greater than min'
	assert_error(limit, fn () ! {
		rand.int_in_range(5, 5)!
	})
	assert_error(limit, fn () ! {
		rand.int_in_range(9, 3)!
	})
	assert_error(limit, fn () ! {
		rand.i32_in_range(5, 5)!
	})
	assert_error(limit, fn () ! {
		rand.i64_in_range(5, 5)!
	})
	assert_error(limit, fn () ! {
		rand.u32_in_range(5, 5)!
	})
	assert_error(limit, fn () ! {
		rand.u64_in_range(5, 5)!
	})
}

fn test_negative_range_bounds_are_supported() {
	for _ in 0 .. 64 {
		v := rand.int_in_range(-10, -5) or { panic(err) }
		assert v >= -10 && v < -5
	}
}

fn test_scaled_float_functions_reject_a_negative_max() {
	limit := 'max has to be non-negative.'
	assert_error(limit, fn () ! {
		rand.f32n(-1)!
	})
	assert_error(limit, fn () ! {
		rand.f64n(-1)!
	})
}

fn test_float_range_functions_reject_an_inverted_range() {
	limit := 'max must be greater than or equal to min'
	assert_error(limit, fn () ! {
		rand.f32_in_range(2, 1)!
	})
	assert_error(limit, fn () ! {
		rand.f64_in_range(2, 1)!
	})
}

fn test_bernoulli_rejects_a_probability_outside_0_to_1() {
	assert_error('-0.5 is not a valid probability value.', fn () ! {
		rand.bernoulli(-0.5)!
	})
	assert_error('1.5 is not a valid probability value.', fn () ! {
		rand.bernoulli(1.5)!
	})
}

fn test_binomial_rejects_a_probability_outside_0_to_1() {
	assert_error('-0.5 is not a valid probability value.', fn () ! {
		rand.binomial(4, -0.5)!
	})
	assert_error('1.5 is not a valid probability value.', fn () ! {
		rand.binomial(4, 1.5)!
	})
}

fn test_normal_and_normal_pair_reject_a_non_positive_sigma() {
	limit := 'Standard deviation must be positive'
	assert_error(limit, fn () ! {
		rand.normal(sigma: 0.0)!
	})
	assert_error(limit, fn () ! {
		rand.normal(sigma: -1.0)!
	})
	assert_error(limit, fn () ! {
		rand.normal_pair(sigma: 0.0)!
	})
	assert_error(limit, fn () ! {
		rand.normal_pair(sigma: -1.0)!
	})
}

fn test_choose_rejects_a_sample_larger_than_the_array() {
	assert_error('Cannot choose 4 elements without replacement from a 3-element array.',
		fn () ! {
			rand.choose([1, 2, 3], 4)!
		})
}

fn test_element_rejects_an_empty_array() {
	assert_error('Cannot choose an element from an empty array.', fn () ! {
		rand.element([]int{})!
	})
}

fn test_shuffle_rejects_a_negative_start() {
	mut a := [1, 2, 3]
	rand.shuffle(mut a, start: -1) or {
		assert err.msg() == "argument 'config.start' must be in range [0, a.len)"
		return
	}
	assert false, 'expected an error, but the call succeeded'
}

fn test_shuffle_rejects_a_start_at_the_array_length() {
	mut a := [1, 2, 3]
	rand.shuffle(mut a, start: 3) or {
		assert err.msg() == "argument 'config.start' must be in range [0, a.len)"
		return
	}
	assert false, 'expected an error, but the call succeeded'
}

fn test_shuffle_rejects_a_negative_end() {
	mut a := [1, 2, 3]
	rand.shuffle(mut a, start: 0, end: -1) or {
		assert err.msg() == "argument 'config.end' must be in range [0, a.len]"
		return
	}
	assert false, 'expected an error, but the call succeeded'
}

fn test_shuffle_rejects_an_end_at_or_below_the_start() {
	mut a := [1, 2, 3]
	rand.shuffle(mut a, start: 1, end: 1) or {
		assert err.msg() == "argument 'config.end' must be greater than 'config.start'"
		return
	}
	assert false, 'expected an error, but the call succeeded'
}

fn test_shuffle_clone_propagates_the_validation_error() {
	assert_error("argument 'config.end' must be greater than 'config.start'", fn () ! {
		rand.shuffle_clone([1, 2, 3], start: 2, end: 1)!
	})
}

fn test_sample_accepts_zero_and_a_larger_than_the_array_k() {
	assert rand.sample([1, 2, 3], 0).len == 0
	assert rand.sample([1, 2, 3], 5).len == 5
}

fn test_zero_length_string_helpers_return_an_empty_string() {
	assert rand.string_from_set('abc', 0) == ''
	assert rand.hex(0) == ''
	assert rand.string(0).len == 0
	assert rand.ascii(0).len == 0
}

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
