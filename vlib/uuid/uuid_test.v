// Copyright 2025 The Go Authors. All rights reserved.
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.
// Based off:   https://github.com/golang/go/blob/master/src/uuid/uuid_test.go
// and          https://github.com/golang/go/blob/master/src/uuid/example_test.go
//
// Go moves the clock of its UUIDv7 tests with testing/synctest; these tests give
// `new_v7_from` a fake clock instead.
@[has_globals]
module uuid

// synctest_start is the time at which a testing/synctest bubble starts in Go,
// 2000-01-01 00:00:00 UTC.
const synctest_start = u64(946_684_800)

const canonical = 'f81d4fae-7dec-11d0-a765-00a0c91e6bf6'

const sample_uuid = UUID([u8(0xf8), 0x1d, 0x4f, 0xae, 0x7d, 0xec, 0x11, 0xd0, 0xa7, 0x65, 0x00,
	0xa0, 0xc9, 0x1e, 0x6b, 0xf6]!)

__global (
	fake_secs  u64
	fake_nanos u64
)

fn fake_now() (u64, u64) {
	return fake_secs, fake_nanos
}

fn version(u UUID) u8 {
	return u[6] >> 4
}

fn variant(u UUID) u8 {
	return u[8] >> 6
}

fn test_new() {
	u := new()
	assert version(u) == 4, u.str()
	assert variant(u) == 0b10, u.str()
	v4 := new_v4()
	assert version(v4) == 4, v4.str()
	assert variant(v4) == 0b10, v4.str()
	v7 := new_v7()
	assert version(v7) == 7, v7.str()
	assert variant(v7) == 0b10, v7.str()
	assert new_v4() != new_v4()
	assert new_v7() != new_v7()
}

// unix_ts_ms is the 48-bit millisecond field of the UUIDv7 `u`.
fn unix_ts_ms(u UUID) u64 {
	mut ms := u64(0)
	for i in 0 .. 6 {
		ms = (ms << 8) | u[i]
	}
	return ms
}

fn check_millis(secs u64, nanos u64) {
	fake_secs, fake_nanos = secs, nanos
	u := new_v7_from(fake_now)
	want := secs * 1000 + nanos / 1_000_000
	assert unix_ts_ms(u) == want, 'at ${secs}s ${nanos}ns, new_v7() = ${u.str()}'
}

// The unix_ts_ms field of a UUIDv7 is set correctly.
fn test_new_v7_millis() {
	check_millis(synctest_start, 0)
	check_millis(synctest_start + 3600, 0)
	// The maximum and the minimum fractional seconds.
	check_millis(synctest_start + 3600, 999_999_999)
	check_millis(synctest_start + 3601, 1)
	// Time goes backwards: UUIDs use the new time.
	check_millis(synctest_start, 0)
}

// The unix_ts_ms field of a UUIDv7 from the real clock is the current time.
fn test_new_v7_real_clock() {
	before, _ := utc_now()
	u := new_v7()
	after, _ := utc_now()
	ms := unix_ts_ms(u)
	assert ms >= before * 1000 && ms < (after + 1) * 1000, u.str()
}

// UUIDv7s generated at the same instant do not collide and are monotonically
// increasing.
fn test_new_v7_collision() {
	fake_secs, fake_nanos = synctest_start, 0
	mut last := new_v7_from(fake_now)
	for _ in 0 .. 3 {
		// Enough iterations to overflow the fractional millisecond component
		// several times.
		for _ in 0 .. (1 << 12) * 3 {
			u := new_v7_from(fake_now)
			assert u.compare(last) == 1, 'out of order:\nprevious: ${last.str()}\n current: ${u.str()}'
			last = u
		}
		// Time advances, but not as quickly as UUIDs are generated.
		fake_nanos += 1_000_000
	}
}

fn test_encode() {
	assert sample_uuid.str() == canonical
	assert '${sample_uuid}' == canonical
	assert 'urn:uuid:${sample_uuid}' == 'urn:uuid:' + canonical
}

fn test_parse_success() {
	assert parse('00000000-0000-0000-0000-000000000000')! == nil_uuid
	assert parse('ffffffff-ffff-ffff-ffff-ffffffffffff')! == max_uuid
	for s in [
		'f81d4fae-7dec-11d0-a765-00a0c91e6bf6',
		'F81D4FAE-7DEC-11D0-A765-00A0C91E6BF6',
		'f81d4fae7dec11d0a76500a0c91e6bf6',
		'{f81d4fae-7dec-11d0-a765-00a0c91e6bf6}',
		'urn:uuid:f81d4fae-7dec-11d0-a765-00a0c91e6bf6',
	]! {
		u := parse(s) or { panic('parse(${s}): ${err}') }
		assert u == sample_uuid, 'parse(${s}) = ${u.str()}'
	}
}

fn test_parse_errors() {
	for s in [
		'',
		'0000000000000-0000-0000-000000000000',
		'00000000-000000000-0000-000000000000',
		'00000000-0000-000000000-000000000000',
		'00000000-0000-0000-00000000000000000',
		'00000000-0000-0000-0000-00000000000',
		'x0000000-0000-0000-0000-000000000000',
		'00000000-x000-0000-0000-000000000000',
		'00000000-0000-x000-0000-000000000000',
		'00000000-0000-0000-x000-000000000000',
		'00000000-0000-0000-0000-x00000000000',
		'{x0000000-0000-0000-0000-000000000000}',
		'urn:uuid:x000000-0000-0000-0000-000000000000',
		'x0000000000000000000000000000000',
		// Some parsers permit hyphens in non-standard locations,
		// but this one does not.
		'0000-0000-0000-0000-0000-0000-0000-0000',
		// Combinations of variant encodings that could be parsed, but are not.
		'{00000000000000000000000000000000}',
		'{urn:uuid:00000000-0000-0000-0000-000000000000}',
		'urn:uuid:00000000000000000000000000000000',
	]! {
		mut message := ''
		u := parse(s) or {
			message = err.msg()
			nil_uuid
		}
		assert message == 'invalid uuid', 'parse(${s}) = ${u.str()}, want an error'
	}
}

fn test_compare() {
	uuids := [nil_uuid, sample_uuid, max_uuid]
	for i in 0 .. uuids.len {
		u := uuids[i]
		assert u.compare(u) == 0, u.str()
		if i == 0 {
			continue
		}
		prev := uuids[i - 1]
		assert u.compare(prev) == 1, '${u.str()} vs ${prev.str()}'
		assert prev.compare(u) == -1, '${prev.str()} vs ${u.str()}'
	}
}

fn test_map_key() {
	mut seen := map[UUID]int{}
	seen[sample_uuid] = 1
	seen[nil_uuid] = 2
	seen[parse(canonical)!] += 10
	assert seen.len == 2
	assert seen[sample_uuid] == 11
	assert seen[nil_uuid] == 2
}

fn test_example_parse() {
	for s in [
		'f81d4fae-7dec-11d0-a765-00a0c91e6bf6',
		'{f81d4fae-7dec-11d0-a765-00a0c91e6bf6}',
		'urn:uuid:f81d4fae-7dec-11d0-a765-00a0c91e6bf6',
		'f81d4fae7dec11d0a76500a0c91e6bf6',
	]! {
		assert parse(s)!.str() == canonical
	}
}

fn test_example_compare() {
	mut ids := [
		parse('f81d4fae-7dec-11d0-a765-00a0c91e6bf6')!,
		parse('00000000-0000-0000-0000-000000000000')!,
		parse('ffffffff-ffff-ffff-ffff-ffffffffffff')!,
	]
	ids.sort_with_compare(fn (a &UUID, b &UUID) int {
		return a.compare(*b)
	})
	mut sorted := []string{}
	for id in ids {
		sorted << id.str()
	}
	assert sorted == [
		'00000000-0000-0000-0000-000000000000',
		'f81d4fae-7dec-11d0-a765-00a0c91e6bf6',
		'ffffffff-ffff-ffff-ffff-ffffffffffff',
	]
}

fn test_parse_checks_every_hex_position_and_byte() {
	compact := canonical.replace('-', '')
	urn_prefix := 'urn:uuid:'
	mut position := 0
	for i, digit in canonical {
		if digit == `-` { continue }
		// Only the selected digit changes across the 256 cases for each format.
		mut raw := compact.bytes()
		mut dashed := canonical.bytes()
		mut braced := '{${canonical}}'.bytes()
		mut urn := (urn_prefix + canonical).bytes()
		for byte in 0 .. 256 {
			raw[position] = u8(byte)
			dashed[i] = u8(byte)
			braced[i + 1] = u8(byte)
			urn[i + urn_prefix.len] = u8(byte)
			valid := (byte >= `0` && byte <= `9`) || (byte >= `a` && byte <= `f`)
				|| (byte >= `A` && byte <= `F`)
			raw_text := raw.bytestr()
			expected := if valid { raw_text.to_lower() } else { '' }
			for text in [raw_text, dashed.bytestr(), braced.bytestr(), urn.bytestr()]! {
				mut rejected := false
				u := parse(text) or {
					rejected = true
					nil_uuid
				}
				assert rejected == !valid, 'position ${position}, byte ${byte}'
				if valid {
					assert u.str().replace('-', '') == expected
				}
			}
		}
		position++
	}
}

fn test_new_v7_fraction_boundaries() {
	nanos := [u64(0), 244, 245, 999_999, 1_000_000, 1_000_245, 999_999_999]
	fractions := [u16(0), 0, 1, 4095, 0, 1, 4095]
	for i, nanosecond in nanos {
		fake_secs, fake_nanos = synctest_start + 86400 + u64(i), nanosecond
		u := new_v7_from(fake_now)
		assert unix_ts_ms(u) == fake_secs * 1000 + nanosecond / 1_000_000
		assert (u16(u[6] & 0x0f) << 8) | u16(u[7]) == fractions[i]
		assert version(u) == 7 && variant(u) == 0b10
	}
	// The largest timestamp representable in the 48-bit millisecond field.
	fake_secs, fake_nanos = 281_474_976_710, 655_000_000
	u := new_v7_from(fake_now)
	assert unix_ts_ms(u) == u64(0xffff_ffff_ffff)
	assert version(u) == 7 && variant(u) == 0b10
}

fn v1_timestamp(u UUID) u64 {
	low := (u64(u[0]) << 24) | (u64(u[1]) << 16) | (u64(u[2]) << 8) | u64(u[3])
	mid := (u64(u[4]) << 8) | u64(u[5])
	hi := (u64(u[6] & 0x0f) << 8) | u64(u[7])
	return (hi << 48) | (mid << 32) | low
}

fn v6_timestamp(u UUID) u64 {
	hi := (u64(u[0]) << 24) | (u64(u[1]) << 16) | (u64(u[2]) << 8) | u64(u[3])
	mid := (u64(u[4]) << 8) | u64(u[5])
	low := (u64(u[6] & 0x0f) << 8) | u64(u[7])
	return (hi << 28) | (mid << 12) | low
}

fn node_of(u UUID) u64 {
	mut node := u64(0)
	for i in 10 .. 16 {
		node = (node << 8) | u64(u[i])
	}
	return node
}

fn clock_seq_of(u UUID) u16 {
	return (u16(u[8] & 0x3f) << 8) | u16(u[9])
}

fn local_id_of(u UUID) u32 {
	return (u32(u[0]) << 24) | (u32(u[1]) << 16) | (u32(u[2]) << 8) | u32(u[3])
}

fn v2_time_high(u UUID) u64 {
	hi := (u64(u[6] & 0x0f) << 8) | u64(u[7])
	mid := (u64(u[4]) << 8) | u64(u[5])
	return (hi << 16) | mid
}

fn reset_time_state() {
	time_mutex.lock()
	time_last_secs = 0
	time_last_100ns = 0
	time_initialized = false
	time_mutex.unlock()
}

fn uuid_100ns(secs u64, nanos u64) u64 {
	return (secs + u64(gregorian_offset_secs)) * 10_000_000 + nanos / 100
}

fn test_version_variant_is_nil() {
	assert sample_uuid.version() == 1
	assert sample_uuid.variant() == 0b10
	assert nil_uuid.is_nil()
	assert !sample_uuid.is_nil()
	assert !max_uuid.is_nil()
	assert !parse('00000000-0000-0000-0000-000000000001')!.is_nil()
	assert !parse('00000000-0000-0001-0000-000000000000')!.is_nil()
}

fn test_namespaces() {
	assert namespace_dns.str() == '6ba7b810-9dad-11d1-80b4-00c04fd430c8'
	assert namespace_url.str() == '6ba7b811-9dad-11d1-80b4-00c04fd430c8'
	assert namespace_oid.str() == '6ba7b812-9dad-11d1-80b4-00c04fd430c8'
	assert namespace_x500.str() == '6ba7b814-9dad-11d1-80b4-00c04fd430c8'
}

// The expected values are from Python's uuid.uuid3.
fn test_new_v3() {
	assert new_v3(namespace_dns, 'www.widgets.com').str() == '3d813cbb-47fb-32ba-91df-831e1593ac29'
	assert new_v3(namespace_dns, 'python.org').str() == '6fa459ea-ee8a-3ca4-894e-db77e160355e'
	assert new_v3(namespace_url, 'hello world').str() == '1ac8da69-0d38-3d76-9610-25ab6ee6dc2f'
	assert new_v3(namespace_oid, '').str() == '596b79dc-00dd-3991-a72f-d3696c38c64f'
	assert new_v3(namespace_x500, 'www.widgets.com').str() == '102cfc0d-1db6-3a54-8ba6-19dd83696511'
	u := new_v3(namespace_dns, 'python.org')
	assert u.version() == 3
	assert u.variant() == 0b10
}

// The expected values are from Python's uuid.uuid5.
fn test_new_v5() {
	assert new_v5(namespace_dns, 'www.widgets.com').str() == '21f7f8de-8051-5b89-8680-0195ef798b6a'
	assert new_v5(namespace_dns, 'python.org').str() == '886313e1-3b8a-5372-9b90-0c9aee199e5d'
	assert new_v5(namespace_url, 'hello world').str() == '7b3d66ac-cb60-5154-8edf-0bcfd0c418b3'
	assert new_v5(namespace_oid, '').str() == '0a68eb57-c88a-5f34-9e9d-27f85e68af4f'
	assert new_v5(namespace_x500, 'www.widgets.com').str() == '6d762c22-e074-570e-a751-1f8c23a3bf97'
	u := new_v5(namespace_dns, 'python.org')
	assert u.version() == 5
	assert u.variant() == 0b10
}

fn test_new_v1() {
	reset_time_state()
	fake_secs, fake_nanos = synctest_start + 1000, 123_456_789
	u := new_v1_from(fake_now)
	assert u.version() == 1
	assert u.variant() == 0b10
	assert v1_timestamp(u) == uuid_100ns(fake_secs, fake_nanos)
	// The node is random, not a MAC address, so the multicast bit is set.
	assert (node_of(u) & (u64(1) << 40)) != 0
}

fn test_new_v1_monotonic() {
	reset_time_state()
	fake_secs, fake_nanos = synctest_start, 0
	mut last := v1_timestamp(new_v1_from(fake_now))
	for _ in 0 .. 100 {
		ts := v1_timestamp(new_v1_from(fake_now))
		assert ts > last
		last = ts
	}
}

fn test_new_v1_clock_seq_backwards() {
	reset_time_state()
	fake_secs, fake_nanos = synctest_start + 10, 0
	first := new_v1_from(fake_now)
	fake_secs = synctest_start
	second := new_v1_from(fake_now)
	assert clock_seq_of(second) == (clock_seq_of(first) + 1) & 0x3fff
	assert v1_timestamp(second) == v1_timestamp(first) + 1
}

fn test_new_v2() {
	reset_time_state()
	fake_secs, fake_nanos = synctest_start, 0
	person := new_v2_from(.person, 1000, fake_now)
	assert person.version() == 2
	assert person.variant() == 0b10
	assert local_id_of(person) == 1000
	assert v2_time_high(person) == uuid_100ns(fake_secs, fake_nanos) >> 32
	assert person[9] == u8(int(Domain.person))
	group := new_v2_from(.group, 2000, fake_now)
	assert group[9] == u8(int(Domain.group))
	assert local_id_of(group) == 2000
	org := new_v2_from(.org, 3000, fake_now)
	assert org[9] == u8(int(Domain.org))
	assert node_of(person) == node_of(group)
	assert node_of(person) == node_of(org)
	assert new_v2(.person, 1000).version() == 2
}

fn test_new_v6() {
	reset_time_state()
	fake_secs, fake_nanos = synctest_start + 2000, 999_999_999
	u := new_v6_from(fake_now)
	assert u.version() == 6
	assert u.variant() == 0b10
	assert v6_timestamp(u) == uuid_100ns(fake_secs, fake_nanos)
}

fn test_new_v6_sorted() {
	reset_time_state()
	fake_secs, fake_nanos = synctest_start, 0
	mut last := new_v6_from(fake_now)
	for _ in 0 .. 100 {
		u := new_v6_from(fake_now)
		assert u.compare(last) == 1
		last = u
	}
	fake_secs += 1
	assert new_v6_from(fake_now).compare(last) == 1
}

fn test_new_v8() {
	data := [16]u8{init: 0x55}
	u := new_v8(data)
	assert u.version() == 8
	assert u.variant() == 0b10
	for i in 0 .. 16 {
		mut want := data[i]
		if i == 6 {
			want = (want & 0x0f) | 0x80
		} else if i == 8 {
			want = (want & 0x3f) | 0x80
		}
		assert u[i] == want, 'byte ${i}'
	}
}

fn test_new_versions_roundtrip() {
	reset_time_state()
	ids := [new_v1(), new_v2(.person, 1), new_v3(namespace_dns, 'a'), new_v4(),
		new_v5(namespace_dns, 'a'), new_v6(), new_v7(), new_v8([16]u8{init: 0x5a})]
	for id in ids {
		assert parse(id.str())! == id
	}
}

// The RFC 9562 Appendix A example UUIDs describe 2022-02-22 19:22:22 UTC;
// the expected timestamp is derived from that date, not from the module.
fn test_timestamp_known_answers() {
	example_100ns := u64(138_648_505_420_000_000)
	u1 := parse('c232ab00-9414-11ec-b3c8-9f6bdeced846')!
	u6 := parse('1ec9414c-232a-6b00-b3c8-9f6bdeced846')!
	assert v1_timestamp(u1) == example_100ns
	assert v6_timestamp(u6) == example_100ns
}

fn test_new_v1_timestamp_max() {
	reset_time_state()
	// The last representable 60-bit timestamp.
	fake_secs, fake_nanos = 103_072_857_660, 684_697_500
	u := new_v1_from(fake_now)
	assert v1_timestamp(u) == u64(0x0fff_ffff_ffff_ffff)
	assert u.version() == 1
	reset_time_state()
}

fn test_new_v6_clock_seq_backwards() {
	reset_time_state()
	fake_secs, fake_nanos = synctest_start + 10, 0
	first := new_v6_from(fake_now)
	fake_secs = synctest_start
	second := new_v6_from(fake_now)
	assert second.compare(first) == 1
	assert clock_seq_of(second) == (clock_seq_of(first) + 1) & 0x3fff
	assert v6_timestamp(second) == v6_timestamp(first) + 1
}

fn test_node_stable() {
	reset_time_state()
	fake_secs, fake_nanos = synctest_start, 0
	n1 := node_of(new_v1_from(fake_now))
	n2 := node_of(new_v2_from(.person, 1, fake_now))
	n6 := node_of(new_v6_from(fake_now))
	assert n1 == n2
	assert n1 == n6
	assert node_of(new_v1_from(fake_now)) == n1
}

fn generate_v1_timestamps(ch chan u64, count int) {
	for _ in 0 .. count {
		ch <- v1_timestamp(new_v1())
	}
}

fn test_concurrent_generation() {
	reset_time_state()
	threads := 8
	per_thread := 100
	ch := chan u64{cap: threads * per_thread}
	for _ in 0 .. threads {
		spawn generate_v1_timestamps(ch, per_thread)
	}
	mut seen := map[u64]bool{}
	for _ in 0 .. threads * per_thread {
		ts := <-ch
		seen[ts] = true
	}
	assert seen.len == threads * per_thread
}
