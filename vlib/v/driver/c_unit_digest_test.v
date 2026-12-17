module driver

import crypto.sha256

fn digest_test_text(seed int, len int) string {
	mut out := []u8{len: len}
	mut x := u32(seed) * 2654435761 + 1
	for i in 0 .. len {
		x = x * 1664525 + 1013904223
		out[i] = u8(`a` + (x >> 24) % 26)
	}
	return out.bytestr()
}

fn test_c_unit_digest_memo_returns_the_sha256_of_each_unit() {
	step := c_unit_digest_step
	declarations := digest_test_text(1, 10 * step + 123)
	mut units := []string{}
	// Units that share the declarations, in whole and in part, and units that do not.
	units << declarations + digest_test_text(2, 5000)
	units << declarations + digest_test_text(3, 70000)
	units << declarations + digest_test_text(3, 70000)
	units << declarations[..3 * step + 17] + digest_test_text(4, 9000)
	units << declarations + digest_test_text(5, 1)
	units << ''
	units << 'x'
	units << declarations[..step]
	units << declarations[..step - 1]
	units << declarations[..step + 1]
	units << digest_test_text(6, 3 * step)
	units << declarations
	units << declarations[..2 * step] + 'y' + declarations[2 * step + 1..]
	units << declarations + digest_test_text(7, 64)
	mut memo := &CUnitDigestMemo{}
	for i, unit in units {
		assert memo.hexhash(unit) == sha256.hexhash(unit), 'unit ${i} of ${unit.len} bytes'
	}
	mut total := i64(0)
	for unit in units {
		total += unit.len
	}
	assert memo.hashed_bytes + memo.reused_bytes == total
}

fn test_c_unit_digest_memo_hashes_shared_declarations_once() {
	step := c_unit_digest_step
	declarations := digest_test_text(8, 100 * step)
	mut memo := &CUnitDigestMemo{}
	first := declarations + digest_test_text(9, 1000)
	assert memo.hexhash(first) == sha256.hexhash(first)
	assert memo.reused_bytes == 0
	assert memo.hashed_bytes == first.len
	for seed in 10 .. 20 {
		before_hashed := memo.hashed_bytes
		before_reused := memo.reused_bytes
		unit := declarations + digest_test_text(seed, 1000 + seed)
		assert memo.hexhash(unit) == sha256.hexhash(unit)
		assert memo.reused_bytes - before_reused == declarations.len
		assert memo.hashed_bytes - before_hashed == 1000 + seed
	}
	// A unit with other declarations shares nothing, and is the text that the next one is
	// compared with.
	other := digest_test_text(21, 50 * step)
	before := memo.reused_bytes
	assert memo.hexhash(other + 'a') == sha256.hexhash(other + 'a')
	assert memo.reused_bytes == before
	assert memo.hexhash(other + 'b') == sha256.hexhash(other + 'b')
	assert memo.reused_bytes - before == other.len
	// The states after the first difference are those of the new unit.
	changed := other[..20 * step] + digest_test_text(22, 30 * step)
	assert memo.hexhash(changed) == sha256.hexhash(changed)
	assert memo.hexhash(other) == sha256.hexhash(other)
	assert memo.hexhash(changed) == sha256.hexhash(changed)
}

// digest_test_common_prefix returns the number of bytes that `a` and `b` share at their start.
fn digest_test_common_prefix(a string, b string) int {
	mut n := 0
	for n < a.len && n < b.len && a[n] == b[n] {
		n++
	}
	return n
}

// digest_test_with_byte returns `text` with another byte at `at`.
fn digest_test_with_byte(text string, at int) string {
	mut bytes := text.bytes()
	bytes[at] = `#`
	return bytes.bytestr()
}

fn test_c_unit_digest_memo_reuses_the_whole_steps_before_the_first_difference() {
	step := c_unit_digest_step
	base := digest_test_text(30, 6 * step + 50)
	// The edges of every step, and a place inside the part after the last whole step.
	mut places := []int{}
	for k in 0 .. 7 {
		for place in [k * step - 1, k * step, k * step + 1] {
			if place >= 0 && place < base.len {
				places << place
			}
		}
	}
	places << base.len - 1
	mut units := []string{}
	for place in places {
		// Each changed unit comes after the unchanged one and before it.
		units << base
		units << digest_test_with_byte(base, place)
	}
	for place in places {
		// Shorter and longer units, after one another and after the whole text.
		units << base[..place]
		units << base[..place] + 'tail'
		units << base
	}
	mut x := u32(31)
	for _ in 0 .. 200 {
		// Units of any length with a difference at any place, in any order.
		x = x * 1664525 + 1013904223
		len := int((x >> 8) % u32(base.len + 1))
		x = x * 1664525 + 1013904223
		unit := base[..len]
		if len > 0 && (x >> 30) != 0 {
			units << digest_test_with_byte(unit, int((x >> 8) % u32(len)))
		} else {
			units << unit
		}
	}
	mut memo := &CUnitDigestMemo{}
	mut previous := ''
	mut reused_some := 0
	mut reused_none := 0
	for i, unit in units {
		before := memo.reused_bytes
		assert memo.hexhash(unit) == sha256.hexhash(unit), 'unit ${i} of ${unit.len} bytes'
		whole_steps := digest_test_common_prefix(previous, unit) / step
		assert memo.reused_bytes - before == i64(whole_steps) * step, 'unit ${i} of ${unit.len} bytes'
		if whole_steps > 0 {
			reused_some++
		} else {
			reused_none++
		}
		previous = unit
	}
	// Both kinds of units have to be among them.
	assert reused_some > 50, 'units that reuse a state: ${reused_some}'
	assert reused_none > 20, 'units that do not: ${reused_none}'
}

fn test_cached_units_of_a_state_share_one_memo() {
	state := V3ModuleCacheState{
		silent: true
	}
	mut memo := state.unit_digests
	text := digest_test_text(23, 3 * c_unit_digest_step)
	assert memo.hexhash(text) == sha256.hexhash(text)
	assert state.unit_digests.hashed_bytes == text.len
	assert memo.hexhash(text) == sha256.hexhash(text)
	assert state.unit_digests.reused_bytes == text.len
}
