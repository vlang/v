// Copyright 2026 The Go Authors. All rights reserved.
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.
// Based off:   https://github.com/golang/go/tree/master/src/uuid
// Last commit: https://github.com/golang/go/commit/0cd3d3e1391ae989cc551c6bae356e6a521a55a1

// Package uuid generates and parses UUIDs as defined in RFC 9562.
// The random components of new UUIDs come from the cryptographically
// secure random number generator of the operating system (`crypto.rand`).
@[has_globals]
module uuid

import crypto.md5
import crypto.rand
import crypto.sha1
import sync
import time

// UUID is a Universally Unique Identifier as specified in RFC 9562.
// UUIDs can be compared with `==` and used as map keys.
pub type UUID = [16]u8

// nil_uuid is the Nil UUID `00000000-0000-0000-0000-000000000000`, defined in
// section 5.9 of RFC 9562.
pub const nil_uuid = UUID([16]u8{})

// max_uuid is the Max UUID `ffffffff-ffff-ffff-ffff-ffffffffffff`, defined in
// section 5.10 of RFC 9562.
pub const max_uuid = UUID([16]u8{init: 0xff})

// namespace_dns is the DNS namespace for name-based UUIDs.
pub const namespace_dns = UUID([u8(0x6b), 0xa7, 0xb8, 0x10, 0x9d, 0xad, 0x11, 0xd1, 0x80, 0xb4,
	0x00, 0xc0, 0x4f, 0xd4, 0x30, 0xc8]!)

// namespace_url is the URL namespace for name-based UUIDs.
pub const namespace_url = UUID([u8(0x6b), 0xa7, 0xb8, 0x11, 0x9d, 0xad, 0x11, 0xd1, 0x80, 0xb4,
	0x00, 0xc0, 0x4f, 0xd4, 0x30, 0xc8]!)

// namespace_oid is the ISO object identifier namespace for name-based UUIDs.
pub const namespace_oid = UUID([u8(0x6b), 0xa7, 0xb8, 0x12, 0x9d, 0xad, 0x11, 0xd1, 0x80, 0xb4,
	0x00, 0xc0, 0x4f, 0xd4, 0x30, 0xc8]!)

// namespace_x500 is the X.500 distinguished name namespace for name-based UUIDs.
pub const namespace_x500 = UUID([u8(0x6b), 0xa7, 0xb8, 0x14, 0x9d, 0xad, 0x11, 0xd1, 0x80, 0xb4,
	0x00, 0xc0, 0x4f, 0xd4, 0x30, 0xc8]!)

const hex_digits = '0123456789abcdef'

// gregorian_offset_secs is the number of seconds from the start of the UUID
// timestamp epoch (1582-10-15) to the Unix epoch (1970-01-01).
const gregorian_offset_secs = 12_219_292_800

__global (
	v7_mutex          &sync.Mutex
	v7_last_secs      u64
	v7_last_timestamp u64
	time_mutex        &sync.Mutex
	time_initialized  bool
	time_last_secs    u64
	time_last_100ns   u64
	time_clock_seq    u16
	time_node         u64
)

fn init() {
	v7_mutex = sync.new_mutex()
	time_mutex = sync.new_mutex()
}

// parse returns the UUID represented by `s`, which can be in any of the forms
// `f81d4fae-7dec-11d0-a765-00a0c91e6bf6`, `{f81d4fae-7dec-11d0-a765-00a0c91e6bf6}`,
// `urn:uuid:f81d4fae-7dec-11d0-a765-00a0c91e6bf6` or `f81d4fae7dec11d0a76500a0c91e6bf6`.
// The hexadecimal digits may be in any case.
@[direct_array_access]
pub fn parse(s string) !UUID {
	mut u := UUID{}
	if s.len == 32 {
		for i in 0 .. 16 {
			hi := hex_value(s[2 * i])
			lo := hex_value(s[2 * i + 1])
			if hi | lo > 0x0f {
				return error('invalid uuid')
			}
			u[i] = (hi << 4) | lo
		}
		return u
	}
	mut text := s
	if s.len == 45 && s.starts_with('urn:uuid:') {
		text = s[9..]
	} else if s.len == 38 && s[0] == `{` && s[37] == `}` {
		text = s[1..37]
	}
	if text.len != 36 || text[8] != `-` || text[13] != `-` || text[18] != `-` || text[23] != `-` {
		return error('invalid uuid')
	}
	mut j := 0
	for i in 0 .. 16 {
		if j == 8 || j == 13 || j == 18 || j == 23 {
			j++
		}
		hi := hex_value(text[j])
		lo := hex_value(text[j + 1])
		if hi | lo > 0x0f {
			return error('invalid uuid')
		}
		u[i] = (hi << 4) | lo
		j += 2
	}
	return u
}

// hex_value is the value of the hexadecimal digit `c`, or 0xff if `c` is not one.
@[inline]
fn hex_value(c u8) u8 {
	return match c {
		`0`...`9` { c - `0` }
		`a`...`f` { c - `a` + 10 }
		`A`...`F` { c - `A` + 10 }
		else { 0xff }
	}
}

// str returns the lowercase hex-and-dash form of `u` defined in RFC 9562,
// like `f81d4fae-7dec-11d0-a765-00a0c91e6bf6`.
@[direct_array_access]
pub fn (u UUID) str() string {
	mut buf := unsafe { malloc_noscan(37) }
	mut j := 0
	for i in 0 .. 16 {
		if i == 4 || i == 6 || i == 8 || i == 10 {
			unsafe {
				buf[j] = `-`
			}
			j++
		}
		unsafe {
			buf[j] = hex_digits[u[i] >> 4]
			buf[j + 1] = hex_digits[u[i] & 0x0f]
		}
		j += 2
	}
	unsafe {
		buf[36] = 0
		return buf.vstring_with_len(36)
	}
}

// compare returns -1 if `u` sorts before `v`, 1 if it sorts after `v`, and 0
// if they are the same, in the big-endian byte order of section 6.11 of RFC 9562.
@[direct_array_access]
pub fn (u UUID) compare(v UUID) int {
	for i in 0 .. 16 {
		if u[i] != v[i] {
			return if u[i] < v[i] { -1 } else { 1 }
		}
	}
	return 0
}

// version returns the version of `u`, the high 4 bits of its 7th byte.
pub fn (u UUID) version() u8 {
	return u[6] >> 4
}

// variant returns the variant of `u`, the high 2 bits of its 9th byte.
// UUIDs of RFC 9562 have variant `0b10`.
pub fn (u UUID) variant() u8 {
	return u[8] >> 6
}

// is_nil reports whether `u` is the Nil UUID.
pub fn (u UUID) is_nil() bool {
	return u == nil_uuid
}

// new returns a new UUID, generated with an algorithm suitable for most purposes.
// At this time it is the same as `new_v4`.
pub fn new() UUID {
	return new_v4()
}

// new_v1 returns a new version 1 UUID: a 60-bit timestamp, a 14-bit clock
// sequence and a 48-bit node. The node is random, with the multicast bit set,
// rather than a MAC address, so that UUIDs do not reveal the hardware address.
// The fields of a version 1 UUID are not ordered by time; use `new_v6` or
// `new_v7` for time-ordered UUIDs.
pub fn new_v1() UUID {
	return new_v1_from(utc_now)
}

// new_v1_from is `new_v1` with the clock `now`.
fn new_v1_from(now fn () (u64, u64)) UUID {
	timestamp, clock_seq, node := next_time_fields(now)
	mut u := UUID{}
	put_u32(mut u, 0, u32(timestamp))
	put_u16(mut u, 4, u16(timestamp >> 32))
	put_version_time_hi(mut u, 1, u16(timestamp >> 48))
	put_clock_seq(mut u, clock_seq)
	put_node(mut u, node)
	return u
}

// Domain is the security domain of a version 2 (DCE Security) UUID.
pub enum Domain {
	person = 0
	group  = 1
	org    = 2
}

// new_v2 returns a new version 2 UUID (DCE Security) for `domain` and the
// local ID `id`. For `person` and `group`, `id` is a POSIX user or group ID;
// for `org` it identifies an organization. The domain is stored in the
// clock-sequence low byte, as RFC 9562 specifies.
pub fn new_v2(domain Domain, id u32) UUID {
	return new_v2_from(domain, id, utc_now)
}

// new_v2_from is `new_v2` with the clock `now`.
fn new_v2_from(domain Domain, id u32, now fn () (u64, u64)) UUID {
	timestamp, clock_seq, node := next_time_fields(now)
	mut u := UUID{}
	put_u32(mut u, 0, id)
	put_u16(mut u, 4, u16(timestamp >> 32))
	put_version_time_hi(mut u, 2, u16(timestamp >> 48))
	u[8] = 0x80 | u8(clock_seq >> 8)
	u[9] = u8(int(domain))
	put_node(mut u, node)
	return u
}

// new_v3 returns a new version 3 UUID: the MD5 hash of `namespace` and `name`.
pub fn new_v3(namespace UUID, name string) UUID {
	return name_uuid(md5.sum(name_bytes(namespace, name)), 3)
}

// new_v4 returns a new version 4 UUID, which holds 122 random bits.
pub fn new_v4() UUID {
	mut u := UUID{}
	fill_random(mut u, 0)
	u.set_version(4)
	u.set_variant(0b10)
	return u
}

// new_v5 returns a new version 5 UUID: the SHA-1 hash of `namespace` and `name`.
pub fn new_v5(namespace UUID, name string) UUID {
	return name_uuid(sha1.sum(name_bytes(namespace, name)), 5)
}

// new_v6 returns a new version 6 UUID: the 60-bit timestamp in its most
// significant bits, so that the UUIDs sort in increasing time order, then a
// 14-bit clock sequence and a 48-bit node.
pub fn new_v6() UUID {
	return new_v6_from(utc_now)
}

// new_v6_from is `new_v6` with the clock `now`.
fn new_v6_from(now fn () (u64, u64)) UUID {
	timestamp, clock_seq, node := next_time_fields(now)
	mut u := UUID{}
	put_u32(mut u, 0, u32(timestamp >> 28))
	put_u16(mut u, 4, u16(timestamp >> 12))
	put_version_time_hi(mut u, 6, u16(timestamp & 0x0fff))
	put_clock_seq(mut u, clock_seq)
	put_node(mut u, node)
	return u
}

// new_v7 returns a new version 7 UUID: the Unix time in milliseconds in its 48
// most significant bits, then a 12-bit fraction of the millisecond and 62
// random bits. The UUIDs it returns always sort in increasing order, except
// when the system clock moves backwards.
pub fn new_v7() UUID {
	return new_v7_from(utc_now)
}

// utc_now is the Unix time as seconds and nanoseconds within the second.
fn utc_now() (u64, u64) {
	now := time.utc()
	return u64(now.unix()), u64(now.nanosecond)
}

// new_v7_from is `new_v7` with the clock `now`. It reads the clock under the
// lock, so that the times it gets increase in the order of the UUIDs.
fn new_v7_from(now fn () (u64, u64)) UUID {
	// The 60-bit timestamp is 48 bits of milliseconds and 12 bits of
	// 1/4096 milliseconds, which RFC 9562 allows in the `rand_a` field.
	v7_mutex.lock()
	secs, nanos := now()
	msecs := nanos / 1_000_000
	frac := nanos - 1_000_000 * msecs
	mut timestamp := (1000 * secs + msecs) << 12
	timestamp += (frac * 4096) / 1_000_000
	if v7_last_secs > secs {
		// The clock moved backwards: the previous UUIDs do not count.
	} else if timestamp <= v7_last_timestamp {
		// Keep the order of the UUIDs that share a timestamp.
		timestamp = v7_last_timestamp + 1
	}
	v7_last_secs = secs
	v7_last_timestamp = timestamp
	v7_mutex.unlock()

	// Leave a gap for the 4 bits of the version.
	hibits := ((timestamp << 4) & 0xffff_ffff_ffff_0000) | (timestamp & 0x0fff)
	mut u := UUID{}
	for i in 0 .. 8 {
		u[i] = u8(hibits >> (56 - 8 * i))
	}
	fill_random(mut u, 8)
	u.set_version(7)
	u.set_variant(0b10)
	return u
}

// new_v8 returns a new version 8 UUID that carries `data`, with the version and
// variant bits set as RFC 9562 requires.
pub fn new_v8(data [16]u8) UUID {
	mut u := UUID(data)
	u.set_version(8)
	u.set_variant(0b10)
	return u
}

// seed_time_state initializes the node and clock sequence of the time-based
// UUIDs from the operating system random number generator.
fn seed_time_state() {
	bytes := rand.bytes(8) or { panic('uuid: ${err}') }
	mut node := u64(0)
	for i in 0 .. 6 {
		node = (node << 8) | u64(bytes[i])
	}
	// The multicast bit marks a node that is not a real MAC address.
	node |= u64(1) << 40
	time_node = node
	time_clock_seq = ((u16(bytes[6]) << 8) | u16(bytes[7])) & 0x3fff
}

// next_time_fields returns a 60-bit UUID timestamp (100 ns intervals since
// 1582-10-15), the 14-bit clock sequence and the 48-bit node for the
// time-based UUID versions. Timestamps that do not increase are adjusted so
// that they stay unique, and a backwards clock advances the clock sequence.
fn next_time_fields(now fn () (u64, u64)) (u64, u16, u64) {
	time_mutex.lock()
	defer {
		time_mutex.unlock()
	}
	if !time_initialized {
		seed_time_state()
		time_initialized = true
	}
	secs, nanos := now()
	mut timestamp := (secs + u64(gregorian_offset_secs)) * 10_000_000 + nanos / 100
	if secs < time_last_secs {
		// The clock moved backwards: use a new clock sequence.
		time_clock_seq = (time_clock_seq + 1) & 0x3fff
	}
	time_last_secs = secs
	if timestamp <= time_last_100ns {
		// Keep the timestamps unique and increasing.
		timestamp = time_last_100ns + 1
	}
	if timestamp > 0x0fff_ffff_ffff_ffff {
		panic('uuid: timestamp does not fit in 60 bits')
	}
	time_last_100ns = timestamp
	return timestamp, time_clock_seq, time_node
}

fn put_u16(mut u UUID, at int, value u16) {
	u[at] = u8(value >> 8)
	u[at + 1] = u8(value)
}

fn put_u32(mut u UUID, at int, value u32) {
	u[at] = u8(value >> 24)
	u[at + 1] = u8(value >> 16)
	u[at + 2] = u8(value >> 8)
	u[at + 3] = u8(value)
}

fn put_version_time_hi(mut u UUID, version u8, time_hi u16) {
	u[6] = version << 4 | u8(time_hi >> 8)
	u[7] = u8(time_hi)
}

fn put_clock_seq(mut u UUID, clock_seq u16) {
	u[8] = 0x80 | u8(clock_seq >> 8)
	u[9] = u8(clock_seq)
}

fn put_node(mut u UUID, node u64) {
	for i in 0 .. 6 {
		u[10 + i] = u8(node >> (40 - 8 * i))
	}
}

// name_bytes returns the namespace bytes followed by the bytes of `name`, the
// input of the name-based UUID hashes.
fn name_bytes(namespace UUID, name string) []u8 {
	mut data := []u8{cap: 16 + name.len}
	for b in namespace {
		data << b
	}
	for b in name.bytes() {
		data << b
	}
	return data
}

// name_uuid turns a hash digest into a UUID of `version`.
fn name_uuid(digest []u8, version u8) UUID {
	mut u := UUID{}
	for i in 0 .. 16 {
		u[i] = digest[i]
	}
	u.set_version(version)
	u.set_variant(0b10)
	return u
}

// fill_random sets the bytes of `u` from `from` on to random values.
fn fill_random(mut u UUID, from int) {
	bytes := rand.bytes(16 - from) or { panic('uuid: ${err}') }
	for i, b in bytes {
		u[from + i] = b
	}
}

fn (mut u UUID) set_version(version u8) {
	u[6] = (u[6] & 0b0000_1111) | (version << 4)
}

fn (mut u UUID) set_variant(variant u8) {
	u[8] = (u[8] & 0b0011_1111) | (variant << 6)
}
