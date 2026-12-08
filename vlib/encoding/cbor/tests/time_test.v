// Tests that `time.Time` auto-tags as RFC 8949 tag 1 (epoch seconds)
// on encode and accepts both tag 0 (RFC 3339 text) and tag 1 (epoch
// seconds, integer or float) on decode.
module main

import encoding.cbor
import os
import time

const epoch_seconds_data = [u8(0xc1), 0x1a, 0x51, 0x4b, 0x67, 0xb0]!

// The test only reads this view of the static byte array.
const epoch_seconds_wire = unsafe { (&epoch_seconds_data[0]).vbytes(epoch_seconds_data.len) }

fn test_time_encode_tag1() {
	t := time.unix(1363896240)
	bytes := cbor.encode[time.Time](t, cbor.EncodeOpts{ initial_cap: epoch_seconds_wire.len })!
	// Wire form: c1 (tag 1) + 1a 51 4b 67 b0 (4-byte uint).
	assert bytes == epoch_seconds_wire, 'got ${bytes.hex()}'
}

fn test_time_decode_tag1() {
	got := cbor.decode[time.Time](epoch_seconds_wire, cbor.DecodeOpts{})!
	assert got.unix() == 1363896240
}

const iso8601_text_data = [u8(0xc0), 0x74, 0x32, 0x30, 0x31, 0x33, 0x2d, 0x30, 0x33, 0x2d, 0x32,
	0x31, 0x54, 0x32, 0x30, 0x3a, 0x30, 0x34, 0x3a, 0x30, 0x30, 0x5a]!

// The test only reads this view of the static byte array.
const iso8601_text_wire = unsafe { (&iso8601_text_data[0]).vbytes(iso8601_text_data.len) }

fn test_time_decode_tag0_iso8601() {
	// Tag 0 + text "2013-03-21T20:04:00Z".
	got := cbor.decode[time.Time](iso8601_text_wire, cbor.DecodeOpts{})!
	assert got.unix() == 1363896240
}

const fractional_epoch_data = [u8(0xc1), 0xfb, 0x41, 0xd4, 0x52, 0xd9, 0xec, 0x20, 0x00, 0x00]!

// The test only reads this view of the static byte array.
const fractional_epoch_wire = unsafe { (&fractional_epoch_data[0]).vbytes(fractional_epoch_data.len) }

fn test_time_decode_tag1_float() {
	got := cbor.decode[time.Time](fractional_epoch_wire, cbor.DecodeOpts{})!
	// 1363896240.5 — half-second offset.
	assert got.unix() == 1363896240
	// Sub-second component is non-zero (~500ms).
	assert got.nanosecond > 0
}

const zoned_subsecond_utc_text = '2024-01-01T00:00:00.000000001Z'

fn test_time_encode_tag0_zoned_subsecond_uses_utc_instant() {
	old_zoneinfo := os.getenv_opt('ZONEINFO')
	os.setenv('ZONEINFO', os.join_path(@VEXEROOT, 'vlib', 'time', 'tzdata', 'zoneinfo.zip'), true)
	defer {
		if old := old_zoneinfo {
			os.setenv('ZONEINFO', old, true)
		} else {
			os.unsetenv('ZONEINFO')
		}
	}
	loc := time.load_location('Asia/Shanghai')!
	t := time.unix_nanosecond(1_704_067_200, 1).in(loc)!
	// Tag 0 uses one byte and the text header uses two.
	bytes := cbor.encode[time.Time](t, cbor.EncodeOpts{ initial_cap: zoned_subsecond_utc_text.len + 3 })!
	v := cbor.decode[cbor.Value](bytes, cbor.DecodeOpts{})!
	assert v is cbor.Tag
	if v is cbor.Tag {
		assert v.number == 0
		content := v.content()
		assert content is cbor.Text
		if content is cbor.Text {
			assert content.value == zoned_subsecond_utc_text
		}
	}
}
