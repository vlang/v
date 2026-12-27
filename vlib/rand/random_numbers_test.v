import rand
import rand.splitmix64
import rand.musl
import rand.mt19937

const rnd_count = 40
const number_seeds = [[u32(42), 0], [u32(256), 0]]

fn get_n_random_ints(seed_data []u32, n int) []int {
	mut values := []int{cap: n}
	rand.seed(seed_data)
	for _ in 0 .. n {
		values << rand.intn(n) or { panic("Couldn't obtain int") }
	}
	return values
}

fn test_rand_reproducibility() {
	for seed in number_seeds {
		array1 := get_n_random_ints(seed, 1000)
		array2 := get_n_random_ints(seed, 1000)
		assert array1.len == array2.len
		assert array1 == array2
	}
}

fn test_rand_u32n() {
	max := u32(16384)
	for _ in 0 .. rnd_count {
		value := rand.u32n(max) or { panic("Couldn't obtain u32") }
		assert value >= 0
		assert value < max
	}
}

fn test_rand_u64n() {
	max := u64(379091181005)
	for _ in 0 .. rnd_count {
		value := rand.u64n(max) or { panic("Couldn't obtain u64") }
		assert value >= 0
		assert value < max
	}
}

fn test_rand_u32_in_range() {
	max := u32(484468466)
	min := u32(316846)
	for _ in 0 .. rnd_count {
		value := rand.u32_in_range(min, max) or { panic("Couldn't obtain u32 in range") }
		assert value >= min
		assert value < max
	}
}

fn test_rand_u64_in_range() {
	max := u64(216468454685163)
	min := u64(6848646868)
	for _ in 0 .. rnd_count {
		value := rand.u64_in_range(min, max) or { panic("Couldn't obtain u64 in range") }
		assert value >= min
		assert value < max
	}
}

fn test_rand_intn() {
	max := 2525642
	for _ in 0 .. rnd_count {
		value := rand.intn(max) or { panic("Couldn't obtain int") }
		assert value >= 0
		assert value < max
	}
}

fn test_rand_i32n() {
	max := i32(2525642)
	for _ in 0 .. rnd_count {
		value := rand.i32n(max) or { panic("Couldn't obtain i32") }
		assert value >= 0
		assert value < max
	}
}

fn test_rand_i64n() {
	max := i64(3246727724653636)
	for _ in 0 .. rnd_count {
		value := rand.i64n(max) or { panic("Couldn't obtain i64") }
		assert value >= 0
		assert value < max
	}
}

fn test_rand_int_in_range() {
	min := -4252
	max := 23054962
	for _ in 0 .. rnd_count {
		value := rand.int_in_range(min, max) or { panic("Couldn't obtain int in range") }
		assert value >= min
		assert value < max
	}
}

fn test_rand_i32_in_range() {
	min := i32(-4252)
	max := i32(23054962)
	for _ in 0 .. rnd_count {
		value := rand.i32_in_range(min, max) or { panic("Couldn't obtain i32 in range") }
		assert value >= min
		assert value < max
	}
}

fn test_rand_i64_in_range() {
	min := i64(-24095)
	max := i64(324058)
	for _ in 0 .. rnd_count {
		value := rand.i64_in_range(min, max) or { panic("Couldn't obtain i64 in range") }
		assert value >= min
		assert value < max
	}
}

fn test_rand_int31() {
	max_u31 := int(0x7FFFFFFF)
	sign_mask := int(u32(0x80000000))
	for _ in 0 .. rnd_count {
		value := rand.int31()
		assert value >= 0
		assert value <= max_u31
		// This statement ensures that the sign bit is zero
		assert (value & sign_mask) == 0
	}
}

fn test_rand_int63() {
	max_u63 := i64(0x7FFFFFFFFFFFFFFF)
	sign_mask := i64(u64(0x8000000000000000))
	for _ in 0 .. rnd_count {
		value := rand.int63()
		assert value >= 0
		assert value <= max_u63
		assert (value & sign_mask) == 0
	}
}

fn test_rand_f32() {
	for _ in 0 .. rnd_count {
		value := rand.f32()
		assert value >= 0.0
		assert value < 1.0
	}
}

fn test_rand_f64() {
	for _ in 0 .. rnd_count {
		value := rand.f64()
		assert value >= 0.0
		assert value < 1.0
	}
}

fn test_rand_f32n() {
	max := f32(357.0)
	for _ in 0 .. rnd_count {
		value := rand.f32n(max) or { panic("Couldn't obtain f32") }
		assert value >= 0.0
		assert value < max
	}
}

fn test_rand_f64n() {
	max := f64(1.52e6)
	for _ in 0 .. rnd_count {
		value := rand.f64n(max) or { panic("Couldn't obtain f64") }
		assert value >= 0.0
		assert value < max
	}
}

fn test_rand_f32_in_range() {
	min := f32(-24.0)
	max := f32(125.0)
	for _ in 0 .. rnd_count {
		value := rand.f32_in_range(min, max) or { panic("Couldn't obtain f32 in range") }
		assert value >= min
		assert value < max
	}
}

fn test_rand_f64_in_range() {
	min := f64(-548.7)
	max := f64(5015.2)
	for _ in 0 .. rnd_count {
		value := rand.f64_in_range(min, max) or { panic("Couldn't obtain f64 in range") }
		assert value >= min
		assert value < max
	}
}

fn test_rand_u8() {
	draws := 256
	mut minimum := u8(255)
	mut minimum_count := 0
	for _ in 0 .. draws {
		x := rand.u8()
		assert x >= 0
		assert x <= 255
		if x < minimum {
			minimum = x
			minimum_count = 1
		} else if x == minimum {
			minimum_count++
		}
	}
	// The last and middle sorted values must both differ from the minimum.
	assert minimum_count < draws
	assert minimum_count <= draws / 2
}

fn test_rand_u16() {
	draws := 65536
	mut minimum := u16(65535)
	mut minimum_count := 0
	mut same_as_previous := 0
	mut previous := u16(0)
	for _ in 0 .. draws {
		x := rand.u16()
		assert x >= 0
		assert x <= 65535
		if x < minimum {
			minimum = x
			minimum_count = 1
		} else if x == minimum {
			minimum_count++
		}
		if previous == x {
			same_as_previous++
			// dump(previous)
			// dump(x)
		}
		previous = x
	}
	assert same_as_previous < 1000
	// The last and middle sorted values must both differ from the minimum.
	assert minimum_count < draws
	assert minimum_count <= draws / 2
}

const string_count = 25

fn test_rand_string_from_set() {
	sets := [
		'0123456789',
		'qwertyuiop',
		'abcdefghijklmnopqrstuvwxyz',
	]
	for charset in sets {
		for _ in 0 .. string_count {
			len := rand.intn(rnd_count) or { panic("Couldn't obtain int") }
			str := rand.string_from_set(charset, len)
			assert str.len == len
			for character in str {
				position := charset.index(character.ascii_str()) or { -1 }
				assert position > -1
			}
		}
	}
}

fn test_rand_fill_buffer_from_set() {
	rand.seed([u32(0), 1])
	outputs := [
		[u8(50), 53, 57, 49, 53, 49, 56, 52, 57, 57],
		[u8(55), 51, 52, 52, 50, 49, 53, 56, 52, 57],
		[u8(56), 53, 52, 48, 52, 48, 57, 49, 50, 53],
		[u8(52), 55, 53, 57, 54, 56, 49, 49, 49, 54],
		[u8(50), 55, 50, 57, 50, 56, 57, 52, 52, 48],
		[u8(49), 48, 48, 57, 57, 53, 49, 54, 50, 50],
		[u8(49), 57, 50, 57, 51, 49, 49, 53, 54, 53],
		[u8(56), 49, 52, 50, 56, 51, 48, 55, 54, 50],
		[u8(50), 55, 54, 55, 48, 54, 50, 56, 51, 52],
		[u8(51), 48, 50, 55, 54, 54, 49, 54, 54, 50],
		[u8(50), 51, 51, 57, 50, 48, 56, 49, 54, 55],
		[u8(51), 54, 51, 55, 56, 50, 54, 48, 51, 51],
	]
	for output in outputs {
		mut buf := []u8{len: 10}
		rand.fill_buffer_from_set('0123456789', mut buf)
		assert buf == output
	}
}

fn test_rand_string() {
	rand.seed([u32(0), 1])
	outputs := [
		'KNffDjUSbjLVyqkNLuklqtsEq',
		'yHxahszRjWILjfqmLoTsIPCaS',
		'JuuHjDLeuEjPMxhRzRUdOnegw',
		'NOJeMKbelMQAgBijGqLgGXgcy',
		'IRnHmuMXuddWLBsyeejpORynj',
		'SNyWxnrFYoWyOSLnIxTzkxdlq',
		'WzzZoOlnqzGKnUASSnlVqMtEg',
		'CveNYBaLaEwguzgwLxilypSDD',
		'XTBFsDOTHmTXcXjdmOqSAuAXz',
		'MFoKXRXLQSeebMegDyUJyaHfu',
		'EzaZjBJJWdGrASWqEPRRNQmgy',
		'gZvLtGiyCYQSKxWBMEqVvTytn',
	]
	for output in outputs {
		assert rand.string(25) == output
	}
}

fn test_rand_hex() {
	rand.seed([u32(0), 1])
	outputs := [
		'035d15ec991bc42f502bcba28',
		'49383ad7d8a51d44929ae9c04',
		'30cdddd88e1963fb9367858e6',
		'34f86c983ae6a38904dac56e8',
		'6b1d08e94fb053688c1f47491',
		'0700b91fea4808116b5deb7bc',
		'c1dbac7941cc16ec81b70ef2a',
		'c1cba301066e81a2df43cf051',
		'51b7adc9dcd9695f004c686d1',
		'a764df15e0009e02d02f88598',
		'2d8393b743092c806537724a0',
		'6b59704086e84f4b62cb11cb1',
		'aebc14a5d7c2d447e6282f7ff',
		'9ca8885813e42cb4380efeb84',
	]
	for output in outputs {
		assert rand.hex(25) == output
	}
}

fn test_rand_ascii() {
	rand.seed([u32(0), 1])
	// Each byte is 33 + the next seeded u32 modulo the 94 visible ASCII characters.
	outputs := [
		r'MvFd$^M%$2D4KKAFRWm&1.wG9',
		r"udpI,;HLlygp:xaOn)F'qj9!?",
		r'Pi{hvBxcy=~F)`4ht*}(IVSeY',
		r'6#Ze9YXsRYw#9X3(-+x5OLCK;',
		r'1|F`E7KfYzX3>.[k;slP}N+@x',
		r'k6Ae:p.H[aI)+G8f1BL&SzBbE',
		r"7@D(a%J|avyY<c#7in,zaAfk'",
		r's^/PWRsj5I73ED1?f>gT3XG82',
		r'\0\t]r{bJQ:b!vZx7=E)=_oN<',
	]
	for output in outputs {
		assert rand.ascii(25) == output
	}
}

fn test_rng_ascii_includes_both_brackets() {
	mut rng := rand.new_default(seed_: [u32(0), 1])
	text := rng.ascii(225)
	assert text.contains('[')
	assert text.contains(']')
}

fn ensure_same_output(mut rng rand.PRNG) {
	trng := rng.type_name()
	println('> ensure a ${trng} instance works as a global generator, and produces the same output as a local one...')
	for _ in 0 .. 100 {
		assert rand.i8() == rng.i8()
		assert rand.i16() == rng.i16()
		assert rand.int() == rng.int()
		assert rand.intn(45) or { 0 } == rng.intn(45) or { 0 }
		assert rand.i32() == rng.i32()
		assert rand.i32n(45) or { 0 } == rng.i32n(45) or { 0 }
		assert rand.i64() == rng.i64()
		assert rand.i64n(45) or { 0 } == rng.i64n(45) or { 0 }
		//
		assert rand.u8() == rng.u8()
		assert rand.u16() == rng.u16()
		assert rand.u32() == rng.u32()
		assert rand.u32n(45) or { 0 } == rng.u32n(45) or { 0 }
		assert rand.u64() == rng.u64()
		assert rand.u64n(45) or { 0 } == rng.u64n(45) or { 0 }
		//
		assert rand.f32() == rng.f32()
		assert rand.f32n(45) or { 0 } == rng.f32n(45) or { 0 }
		assert rand.f64() == rng.f64()
		assert rand.f64n(45) or { 0 } == rng.f64n(45) or { 0 }
	}
}

fn test_new_global_rng() {
	old := rand.get_current_rng()

	// MuslRNG
	mut rng1a := musl.MuslRNG{}
	mut rng1b := musl.MuslRNG{}
	seed1 := [u32(1234)]

	rand.set_rng(rng1a)
	rand.seed(seed1)
	rng1b.seed(seed1)
	ensure_same_output(mut rng1b)

	// SplitMix64RNG
	mut rng2a := splitmix64.SplitMix64RNG{}
	mut rng2b := splitmix64.SplitMix64RNG{}
	seed2 := [u32(2325), 14]

	rand.set_rng(rng2a)
	rand.seed(seed2)
	rng2b.seed(seed2)
	ensure_same_output(mut rng2b)

	// MT19937RNG
	mut rng3a := mt19937.MT19937RNG{}
	mut rng3b := mt19937.MT19937RNG{}
	seed3 := [u32(0xcafe), 234]

	rand.set_rng(rng3a)
	rand.seed(seed3)
	rng3b.seed(seed3)
	ensure_same_output(mut rng3b)

	rand.set_rng(old)
}

fn test_empty_shuffle_and_choose() {
	mut a := []int{}
	rand.shuffle(mut a) or {
		assert false, err.msg()
		return
	}
	assert a.len == 0
	assert rand.shuffle_clone(a)!.len == 0
	assert rand.choose(a, 0)!.len == 0
	if _ := rand.choose(a, 1) {
		assert false, 'cannot choose one element from an empty array'
	}
}

fn test_empty_shuffle_rejects_invalid_bounds() {
	mut a := []int{}
	rand.shuffle(mut a, end: 1) or { return }
	assert false, 'nonzero end on an empty array should fail'
}

fn test_shuffle() {
	mut arrays := [][]int{cap: number_seeds.len + 2}
	arrays << [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]
	arrays << [9, 8, 7, 6, 5, 4, 3, 2, 1, 0]
	for seed in number_seeds {
		a := get_n_random_ints(seed, 10)
		arrays << a
	}
	mut digits := [10][10]int{}
	for mut a in arrays {
		o := a.clone()
		for _ in 0 .. 100 {
			rand.shuffle(mut a) or { panic('shuffle failed') }
			assert *a != o
			for idx in 0 .. 10 {
				digits[idx][a[idx]]++
			}
		}
	}
	for digit in 1 .. 10 {
		assert digits[0] != digits[digit]
	}
	for digit in 0 .. 10 {
		for idx in 0 .. 10 {
			assert digits[digit][idx] >= 10
		}
		// eprintln('digits[${digit}]: ${digits[digit]}')
	}
}

fn test_shuffle_partial() {
	mut a := [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]
	mut b := a.clone()

	rand.shuffle(mut a, start: 4)!
	assert a[..4] == b[..4]

	a = b.clone()
	rand.shuffle(mut a, start: 3, end: 7)!
	assert a[..3] == b[..3]
	assert a[7..] == b[7..]
}

fn test_shuffle_clone() {
	original := [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]
	mut a := original.clone()
	mut results := [10][]int{}
	for idx in 0 .. results.len {
		results[idx] = rand.shuffle_clone(a) or { panic('shuffle failed') }
	}
	assert original == a
	for idx in 1 .. results.len {
		assert results[idx].len == 10
		assert results[idx] != results[0]
		assert results[idx] != original
	}
}

fn test_choose() {
	lengths := [1, 3, 4, 5, 6, 7]
	a := ['one', 'two', 'three', 'four', 'five', 'six', 'seven']
	for length in lengths {
		b := rand.choose(a, length)!
		assert b.len == length
		for element in b {
			assert element in a
			// make sure every element occurs once
			mut occurrences := 0
			for e in b {
				if e == element {
					occurrences++
				}
			}
			assert occurrences == 1
		}
	}
}

fn test_sample() {
	k := 20
	a := ['heads', 'tails']
	b := rand.sample(a, k)
	assert b.len == k
	for element in b {
		assert element in a
	}
}

fn test_element1() {
	a := ['one', 'two', 'four', 'five', 'six', 'seven']
	for _ in 0 .. 30 {
		e := rand.element(a)!
		assert e in a
		assert 'three' != e
	}
}

fn test_element2() {
	for _ in 0 .. 30 {
		e := rand.element([1, 2, 5, 6, 7, 8])!
		assert e in [1, 2, 5, 6, 7, 8]
		assert 3 != e
		assert 4 != e
	}
}

fn test_proper_masking() {
	under32 := []int{len: 10, init: index * 0 + rand.intn(1073741823)!}
	assert under32 != [0].repeat(10)

	over32 := []int{len: 10, init: index * 0 + rand.intn(1073741824)!}
	assert over32 != [0].repeat(10)

	under64 := []i64{len: 10, init: index * 0 + rand.i64n(i64(4611686018427387903))!}
	assert under64 != [i64(0)].repeat(10)

	over64 := []i64{len: 10, init: index * 0 + rand.i64n(i64(4611686018427387904))!}
	assert over64 != [i64(0)].repeat(10)

	almost_full32 := []int{len: 10, init: index * 0 + rand.intn(2147483647)!}
	assert almost_full32 != [0].repeat(10)

	almost_full64 := []i64{len: 10, init: index * 0 + rand.i64n(i64(9223372036854775807))!}
	assert almost_full64 != [i64(0)].repeat(10)
}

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

fn test_signed_ranges_span_more_than_the_signed_maximum() {
	mut rng := rand.new_default(seed_: [u32(42), 0])
	mut reference := rand.new_default(seed_: [u32(42), 0])
	for _ in 0 .. rnd_count {
		// Flipping the sign bit maps each unsigned offset to the signed interval.
		assert rng.i32_in_range(min_i32, max_i32)! == i32(reference.u32n(max_u32)! ^ (u32(1) << 31))
		assert rng.i64_in_range(min_i64, max_i64)! == i64(reference.u64n(max_u64)! ^ (u64(1) << 63))
		expected := if sizeof(int) == 8 {
			int(reference.u64n(max_u64)! ^ (u64(1) << 63))
		} else {
			int(reference.u32n(max_u32)! ^ (u32(1) << 31))
		}
		assert rng.int_in_range(min_int, max_int)! == expected
	}
	assert rng.i32_in_range(min_i32, min_i32 + 1)! == min_i32
	assert rng.i64_in_range(max_i64 - 1, max_i64)! == max_i64 - 1
}

fn test_int_bounds_preserve_seeded_sequences() {
	mut rng := rand.new_default(seed_: [u32(42), 0])
	mut reference := rand.new_default(seed_: [u32(42), 0])
	for _ in 0 .. rnd_count {
		assert rng.intn(100)! == int(reference.u32n(100)!)
		assert rng.int_in_range(-20, 50)! == int(reference.u32n(70)!) - 20
	}
	if sizeof(int) == 8 {
		for limit in [u64(4_294_967_296), 5_000_000_000] {
			for _ in 0 .. rnd_count {
				assert rng.intn(int(limit))! == int(reference.u64n(limit)!)
				assert rng.int_in_range(-1, int(limit) - 1)! == int(reference.u64n(limit)!) - 1
			}
		}
	}
}
