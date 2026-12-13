import hash.crc32
import encoding.hex

const reflected_test_polys = [crc32.ieee, crc32.crc32c, crc32.crc32k, crc32.crc32q_reflected]
const ieee_test_table = crc32.new(crc32.ieee)
const crc32c_test_table = crc32.new(crc32.crc32c)
const reflected_test_tables = [ieee_test_table, crc32c_test_table, crc32.new(crc32.crc32k),
	crc32.new(crc32.crc32q_reflected)]

@[inline]
fn crc32_fixture_bytes(text string) []u8 {
	// The checksum functions only read this view of the fixture.
	return unsafe { text.str.vbytes(text.len) }
}

fn sum_for_reflected_poly(poly u32, data []u8) u32 {
	return match poly {
		crc32.ieee { crc32.sum(data) }
		crc32.crc32c { crc32.sum_crc32c(data) }
		crc32.crc32k { crc32.sum_crc32k(data) }
		crc32.crc32q_reflected { crc32.sum_with_poly(crc32.crc32q_reflected, data) }
		else { panic('unexpected polynomial in test') }
	}
}

fn expected_reflected_crc_123456789(poly u32) u32 {
	return match poly {
		crc32.ieee { u32(0xcbf43926) }
		crc32.crc32c { u32(0xe3069283) }
		crc32.crc32k { u32(0x2d3dd0ae) }
		crc32.crc32q_reflected { u32(0xa9cc8179) }
		else { panic('unexpected polynomial in test') }
	}
}

fn expected_reflected_crc_a(poly u32) u32 {
	return match poly {
		crc32.ieee { u32(0xe8b7be43) }
		crc32.crc32c { u32(0xc1d04330) }
		crc32.crc32k { u32(0x0da2aa8a) }
		crc32.crc32q_reflected { u32(0x248ca0a3) }
		else { panic('unexpected polynomial in test') }
	}
}

fn assert_reflected_poly_paths_match(poly u32, data []u8, checksum u32) {
	assert checksum == crc32.sum_with_poly(poly, data)
	assert checksum == sum_for_reflected_poly(poly, data)
}

fn test_hash_crc32() {
	b1 := crc32_fixture_bytes('testing crc32')
	sum1 := crc32.sum(b1)
	assert sum1 == u32(1212124400)
	assert sum1.hex() == '483f8cf0'

	b2 := crc32_fixture_bytes('testing crc32 again')
	sum2 := ieee_test_table.checksum(b2)
	assert sum2 == u32(1420327025)
	assert sum2.hex() == '54a87871'
}

fn test_hash_crc32_variants() {
	data := crc32_fixture_bytes('123456789')
	for index, poly in reflected_test_polys {
		expected := expected_reflected_crc_123456789(poly)
		assert sum_for_reflected_poly(poly, data) == expected
		assert_reflected_poly_paths_match(poly, data, reflected_test_tables[index].checksum(data))
	}
}

fn test_hash_crc32q_standard() {
	data := crc32_fixture_bytes('123456789')
	assert crc32.sum_crc32q(data) == u32(0x3010bf7f)
	assert crc32.sum_with_poly(crc32.crc32q, data) == u32(0x3010bf7f)
	assert crc32.sum_crc32q(crc32_fixture_bytes('a')) == u32(0xd1112b6b)
}

fn test_hash_crc32_update() {
	data := crc32_fixture_bytes('123456789')
	part1 := data[..4]
	part2 := data[4..]

	mut acc := u32(0)
	acc = ieee_test_table.update(acc, part1)
	acc = ieee_test_table.update(acc, part2)

	assert acc == ieee_test_table.checksum(data)
	assert acc.hex() == 'cbf43926'
}

fn test_hash_crc32_edge_cases() {
	empty := crc32_fixture_bytes('')
	one := crc32_fixture_bytes('a')
	for poly in reflected_test_polys {
		assert sum_for_reflected_poly(poly, empty) == u32(0)
		assert sum_for_reflected_poly(poly, one) == expected_reflected_crc_a(poly)
	}
	assert crc32.sum_crc32q(empty) == u32(0)
}

fn test_hash_crc32_sum_with_poly() {
	data := crc32_fixture_bytes('variant helper')
	for index, poly in reflected_test_polys {
		c := reflected_test_tables[index]
		assert_reflected_poly_paths_match(poly, data, c.checksum(data))
	}
	assert crc32.sum_with_poly(crc32.crc32q, data) == crc32.sum_crc32q(data)
}

fn test_hash_crc32_sum_with_poly_custom() {
	data := crc32_fixture_bytes('custom poly checksum')
	poly := u32(0xa833982b)

	assert crc32.sum_with_poly(poly, data) == crc32.new(poly).checksum(data)
}

fn test_hash_crc32_all_polys_consistent() {
	data := crc32_fixture_bytes('all polys consistent')
	part1 := data[..7]
	part2 := data[7..]

	for index, poly in reflected_test_polys {
		c := reflected_test_tables[index]
		full := c.checksum(data)

		mut split := u32(0)
		split = c.update(split, part1)
		split = c.update(split, part2)

		assert full == split
		assert full == sum_for_reflected_poly(poly, data)
	}
}

fn test_hash_crc32_streaming_chunk_sizes() {
	text := 'streaming data block '.repeat(64)
	data := crc32_fixture_bytes(text)
	for c in reflected_test_tables {
		expected := c.checksum(data)
		for chunk_size in [1, 2, 3, 5, 7, 16, 31, 64, 128]! {
			mut state := ~u32(0)
			mut start := 0
			for start < data.len {
				end := if start + chunk_size < data.len { start + chunk_size } else { data.len }
				state = c.update_state(state, data[start..end])
				start = end
			}
			assert ~state == expected
		}
	}
}

fn test_hash_crc32_update_state() {
	data := crc32_fixture_bytes('stateful streaming')
	part1 := data[..5]
	part2 := data[5..]
	mut state := ~u32(0)
	state = crc32c_test_table.update_state(state, part1)
	state = crc32c_test_table.update_state(state, part2)

	assert ~state == crc32c_test_table.checksum(data)
}

fn test_crc32q_aixm_codewords() ! {
	// EUROCONTROL AIXM Primer 4.5, table 6.1: each data/checksum codeword has zero residue.
	// https://reveng.sourceforge.io/crc-catalogue/17plus.htm#crc.cat.crc-32-aixm
	for codeword in [
		'3438303633374ea5a7c704',
		'3031363334313145a1ae5741',
		'3438303633374e3031363334313145a1ba30ee',
		'3738326c297100',
		'3438303633374e30313633343131453738326a259f4e',
		'34362e37266d25c1',
		'3438303633374e303136333431314534362e372f866d6d',
		'3438303633374e303136333431314537383234362e375e5dc940',
	] {
		bytes := hex.decode(codeword)!
		assert crc32.sum_crc32q(bytes) == 0
		assert crc32.sum_with_poly(crc32.crc32q, bytes) == 0
	}
	assert crc32.sum_crc32q([]u8{}) == 0
	assert crc32.sum_crc32q('123456789'.bytes()) != crc32.sum_with_poly(crc32.crc32q_reflected, '123456789'.bytes())
}
