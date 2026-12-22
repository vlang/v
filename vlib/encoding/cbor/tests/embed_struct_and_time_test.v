import encoding.cbor
import os
import time

struct Inner {
	a int
}

struct Outer {
	Inner
	b int
}

@[inline]
fn borrow_embed_wire(wire string) []u8 {
	// The fixture is a static string literal and the decoder only reads it.
	return unsafe { wire.str.vbytes(wire.len) }
}

const flat_embed_wire = borrow_embed_wire('\xa2\x61\x61\x01\x61\x62\x02')

fn test_decode_flattened_embed() {
	bytes := flat_embed_wire
	result := cbor.decode[Outer](bytes, cbor.DecodeOpts{ deny_unknown_fields: true })!
	assert result.a == 1
	assert result.b == 2
}

const nested_embed_wire = borrow_embed_wire('\xa2\x65\x49\x6e\x6e\x65\x72\xa1\x61\x61\x01\x61\x62\x02')
const canonical_nested_embed_wire = borrow_embed_wire('\xa2\x61\x62\x02\x65\x49\x6e\x6e\x65\x72\xa1\x61\x61\x01')

fn test_nested_embed_wire_format_is_preserved() {
	original := Outer{Inner{1}, 2}
	bytes := cbor.encode(original, cbor.EncodeOpts{ initial_cap: nested_embed_wire.len })!
	assert bytes == nested_embed_wire
	assert cbor.decode[Outer](bytes, cbor.DecodeOpts{})! == original
	canonical := cbor.encode(original, cbor.EncodeOpts{ canonical: true, initial_cap: canonical_nested_embed_wire.len })!
	assert canonical == canonical_nested_embed_wire
	assert cbor.decode[Outer](canonical, cbor.DecodeOpts{})! == original
}

struct Middle {
	Inner
	m string
}

struct Deep {
	Middle
	z bool
}

const flat_deep_embed_wire = borrow_embed_wire('\xa3\x61\x61\x03\x61\x6d\x61\x78\x61\x7a\xf5')
const partial_deep_embed_wire = borrow_embed_wire('\xa3\x65\x49\x6e\x6e\x65\x72\xa1\x61\x61\x03\x61\x6d\x61\x78\x61\x7a\xf5')

fn test_multilevel_embeds_and_partial_nesting() {
	value := cbor.decode[Deep](flat_deep_embed_wire, cbor.DecodeOpts{ deny_unknown_fields: true })!
	assert value.a == 3
	assert value.m == 'x'
	assert value.z
	encoded := cbor.encode(value, cbor.EncodeOpts{ initial_cap: 26 })!
	assert cbor.decode[Deep](encoded, cbor.DecodeOpts{})! == value
	// A nested Inner is also visible through the flattened Middle.
	assert cbor.decode[Deep](partial_deep_embed_wire, cbor.DecodeOpts{ deny_unknown_fields: true })! == value
}

struct Shadow {
	Inner
	a int
}

const shadowed_embed_wire = borrow_embed_wire('\xa2\x65\x49\x6e\x6e\x65\x72\xa1\x61\x61\x09\x61\x61\x02')

fn test_outer_fields_shadow_promoted_fields() {
	value := cbor.decode[Shadow](shadowed_embed_wire, cbor.DecodeOpts{})!
	assert value.a == 2
	assert value.Inner.a == 9
}

const nested_field_orders = [false, true]

fn test_mixed_nested_and_flat_fields_follow_wire_order() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 14 })
	for nested_first in nested_field_orders {
		p.reset()
		p.pack_map_header(2)
		if !nested_first {
			p.pack_text('a')
			p.pack_int(1)
		}
		p.pack_text('Inner')
		p.pack(Inner{9})!
		if nested_first {
			p.pack_text('a')
			p.pack_int(1)
		}
		value := cbor.decode[Outer](p.bytes(), cbor.DecodeOpts{})!
		assert value.a == if nested_first { 1 } else { 9 }
	}
}

@[cbor_rename_all: 'kebab-case']
struct Details {
	long_name string
	count     int @[cbor: 'n']
	ignored   int @[skip]
	values    []int
	labels    map[string]string
	maybe     ?int
}

struct Detailed {
	Details
	b int
}

struct FlatDetails {
	long_name string @[cbor: 'long-name']
	n         int
	values    []int
	labels    map[string]string
	maybe     ?int
	b         int
}

const flat_embed_int_values = [1, 2]
const flat_embed_labels = {
	'key': 'value'
}
const flat_embed_optional_values = [?int(none), ?int(5)]

fn test_flat_embedded_attributes_options_and_collections() {
	for optional in flat_embed_optional_values {
		flat := FlatDetails{
			long_name: 'name'
			n:         7
			values:    flat_embed_int_values
			labels:    flat_embed_labels
			maybe:     optional
			b:         4
		}
		bytes := cbor.encode(flat, cbor.EncodeOpts{ initial_cap: 57 })!
		value := cbor.decode[Detailed](bytes, cbor.DecodeOpts{ deny_unknown_fields: true })!
		assert value.long_name == 'name'
		assert value.count == 7
		assert value.ignored == 0
		assert value.values.len == 2
		assert value.values[0] == 1
		assert value.values[1] == 2
		assert value.labels.len == 1
		assert value.labels['key'] or { panic('missing key label') } == 'value'
		assert value.maybe == optional
		assert value.b == 4
	}
}

struct SkippedEmbed {
	Inner  @[skip]
	b     int
}

struct OrdinaryNested {
	inner Inner
	b     int
}

fn test_nonembedded_and_skipped_fields_are_not_flattened() {
	bytes := flat_embed_wire
	assert cbor.decode[SkippedEmbed](bytes, cbor.DecodeOpts{})!.a == 0
	decoded := cbor.decode[OrdinaryNested](bytes, cbor.DecodeOpts{})!
	assert decoded.inner.a == 0
	if _ := cbor.decode[SkippedEmbed](bytes, cbor.DecodeOpts{ deny_unknown_fields: true }) {
		assert false
	}
	if _ := cbor.decode[OrdinaryNested](bytes, cbor.DecodeOpts{ deny_unknown_fields: true }) {
		assert false
	}
	assert decoded.b == 2

	ordinary := OrdinaryNested{Inner{3}, 5}
	encoded := cbor.encode(ordinary, cbor.EncodeOpts{ initial_cap: 14 })!
	assert cbor.decode[OrdinaryNested](encoded, cbor.DecodeOpts{})! == ordinary
}

const indefinite_flat_embed_wire = borrow_embed_wire('\xbf\x61\x61\x01\x61\x62\x02\xff')
const rejected_strict_embed_wires = [
	borrow_embed_wire('\xa2\x61\x61\x01\x61\x61\x02'),
	borrow_embed_wire('\xa1\x61\x61\x61\x78'),
	borrow_embed_wire('\xa1\x61\x63\x03'),
]!

fn test_flattened_embed_strict_errors_and_indefinite_maps() {
	assert cbor.decode[Outer](indefinite_flat_embed_wire, cbor.DecodeOpts{ deny_unknown_fields: true })!.a == 1
	for bytes in rejected_strict_embed_wires {
		if _ := cbor.decode[Outer](bytes, cbor.DecodeOpts{
			deny_duplicate_keys: true
			deny_unknown_fields: true
		}) {
			assert false, 'expected strict decode to reject ${bytes.hex()}'
		}
	}
}

struct OtherInner {
	a int
}

struct AmbiguousEmbeds {
	Inner
	OtherInner
}

const ambiguous_embed_wire = borrow_embed_wire('\xa1\x61\x61\x07')

fn test_first_declared_embed_wins_ambiguous_promoted_names() {
	value := cbor.decode[AmbiguousEmbeds](ambiguous_embed_wire, cbor.DecodeOpts{})!
	assert value.Inner.a == 7
	assert value.OtherInner.a == 0
}

// Tests that `time.Time` auto-tags as RFC 8949 tag 1 (epoch seconds)
// on encode and accepts both tag 0 (RFC 3339 text) and tag 1 (epoch
// seconds, integer or float) on decode.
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
