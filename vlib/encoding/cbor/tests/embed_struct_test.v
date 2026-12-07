import encoding.cbor

struct Inner {
	a int
}

struct Outer {
	Inner
	b int
}

const flat_embed_wire = [u8(0xa2), 0x61, 0x61, 0x01, 0x61, 0x62, 0x02]

fn test_decode_flattened_embed() {
	bytes := flat_embed_wire
	result := cbor.decode[Outer](bytes, cbor.DecodeOpts{ deny_unknown_fields: true })!
	assert result.a == 1
	assert result.b == 2
}

const nested_embed_wire = [u8(0xa2), 0x65, 0x49, 0x6e, 0x6e, 0x65, 0x72, 0xa1, 0x61, 0x61, 0x01,
	0x61, 0x62, 0x02]
const canonical_nested_embed_wire = [u8(0xa2), 0x61, 0x62, 0x02, 0x65, 0x49, 0x6e, 0x6e, 0x65,
	0x72, 0xa1, 0x61, 0x61, 0x01]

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

const flat_deep_embed_wire = [u8(0xa3), 0x61, 0x61, 0x03, 0x61, 0x6d, 0x61, 0x78, 0x61, 0x7a, 0xf5]
const partial_deep_embed_wire = [u8(0xa3), 0x65, 0x49, 0x6e, 0x6e, 0x65, 0x72, 0xa1, 0x61, 0x61,
	0x03, 0x61, 0x6d, 0x61, 0x78, 0x61, 0x7a, 0xf5]

fn test_multilevel_embeds_and_partial_nesting() {
	value := cbor.decode[Deep](flat_deep_embed_wire, cbor.DecodeOpts{ deny_unknown_fields: true })!
	assert value.a == 3
	assert value.m == 'x'
	assert value.z
	assert cbor.decode[Deep](cbor.encode(value, cbor.EncodeOpts{})!, cbor.DecodeOpts{})! == value
	// A nested Inner is also visible through the flattened Middle.
	assert cbor.decode[Deep](partial_deep_embed_wire, cbor.DecodeOpts{ deny_unknown_fields: true })! == value
}

struct Shadow {
	Inner
	a int
}

const shadowed_embed_wire = [u8(0xa2), 0x65, 0x49, 0x6e, 0x6e, 0x65, 0x72, 0xa1, 0x61, 0x61, 0x09,
	0x61, 0x61, 0x02]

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
		bytes := cbor.encode(flat, cbor.EncodeOpts{})!
		value := cbor.decode[Detailed](bytes, cbor.DecodeOpts{ deny_unknown_fields: true })!
		assert value.long_name == 'name'
		assert value.count == 7
		assert value.ignored == 0
		assert value.values == [1, 2]
		assert value.labels == {
			'key': 'value'
		}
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
	assert cbor.decode[OrdinaryNested](cbor.encode(ordinary, cbor.EncodeOpts{})!, cbor.DecodeOpts{})! == ordinary
}

const indefinite_flat_embed_wire = [u8(0xbf), 0x61, 0x61, 0x01, 0x61, 0x62, 0x02, 0xff]
const rejected_strict_embed_wires = [
	[u8(0xa2), 0x61, 0x61, 0x01, 0x61, 0x61, 0x02],
	[u8(0xa1), 0x61, 0x61, 0x61, 0x78],
	[u8(0xa1), 0x61, 0x63, 0x03],
]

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

const ambiguous_embed_wire = [u8(0xa1), 0x61, 0x61, 0x07]

fn test_first_declared_embed_wins_ambiguous_promoted_names() {
	value := cbor.decode[AmbiguousEmbeds](ambiguous_embed_wire, cbor.DecodeOpts{})!
	assert value.Inner.a == 7
	assert value.OtherInner.a == 0
}
