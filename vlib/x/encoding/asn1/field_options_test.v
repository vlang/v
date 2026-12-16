module asn1

struct StringOption {
	src         string
	cls         string
	tagnum      int
	mode        string
	inner       string
	optional    bool
	has_default bool
	err         IError
}

fn test_parse_string_option() ! {
	data := [
		// should parseable
		StringOption{'application:20;explicit;inner:5', 'application', 20, 'explicit', '5', false, false, none},
		StringOption{'private:0x20;implicit;inner:5', 'private', 32, 'implicit', '5', false, false, none},
		StringOption{'context_specific:0x20;implicit;inner:5', 'context_specific', 32, 'implicit', '5', false, false, none},
		StringOption{'private:0x20;implicit;inner:5; optional', 'private', 32, 'implicit', '5', true, false, none},
		StringOption{'private:0x20;implicit;inner:5; has_default', 'private', 32, 'implicit', '5', false, true, none},
		StringOption{'private:0x20;implicit;inner:5; optional; has_default', 'private', 32, 'implicit', '5', true, true, none},
		// not parseable
		// Without mode or inner
		StringOption{'application:20', 'application', 0, '', '5', false, false, error('Invalid zonk or uncorerct mode value')},
		StringOption{'application:20; inner:4', 'application', 0, '', '0', false, false, error('Invalid zonk or uncorerct mode value')},
		StringOption{'application:20; implicit', 'application', 0, '', '0', false, false, error('You provides incorrect inner number')},
		StringOption{'implicit;inner:33', '', -1, 'implicit', '33', false, false, error('You provides incorrect inner number')},
	]
	for i, item in data {
		// dump(i)
		fo := FieldOptions.from_string(item.src) or {
			assert err == item.err
			continue
		}
		assert fo.cls == item.cls
		assert fo.tagnum == item.tagnum
		assert fo.optional == item.optional
		assert fo.has_default == item.has_default
		assert fo.mode == item.mode
		assert fo.inner == item.inner
	}
}

struct TagMarker {
	attr string
	cls  string
	num  int
	err  IError
}

fn test_tag_marker_parsing() ! {
	data := [
		// normal
		TagMarker{'application:100', 'application', 100, none},
		TagMarker{'context_specific:100', 'context_specific', 100, none},
		// normal with hex number
		TagMarker{'private:0x54', 'private', 0x54, none},
		// normal with spaces should be allowed
		TagMarker{'application: 0x20', 'application', 0x20, none},
		TagMarker{'    application   : 0x20    ', 'application', 0x20, none},
		// universal should not allowed
		TagMarker{'universal:0x5f', 'universal', 0x5f, error('not a tag marker')},
		// bad tag key should error
		TagMarker{'embuh: 0x20', '', 0x20, error('not a tag marker')},
		TagMarker{'private_embuh: 0x20', '', 0x20, error('bad tag name')},
		// key without number also error
		TagMarker{'private_embuh', '', 0, error('bad tag marker length')},
		TagMarker{'private:', 'private', 0, error('bad tag number')},
		TagMarker{'private:bb', 'private', 0, error('bad tag number')},
	]
	for item in data {
		k, v := parse_tag_marker(item.attr) or {
			assert err == item.err
			continue
		}
		assert k == item.cls
		assert v.int() == item.num
	}
}

struct ModeMarker {
	attr  string
	value string
	err   IError
}

fn test_mode_marker_parsing() ! {
	data := [
		// the normal right thing
		ModeMarker{'explicit', 'explicit', none},
		ModeMarker{'implicit', 'implicit', none},
		// with spaces is allowed
		ModeMarker{'    implicit ', 'implicit', none},
		ModeMarker{'    explicit    ', 'explicit', none},
		// bad key or value
		ModeMarker{'xx_implicit', '', error('not mode marker')},
		ModeMarker{'implicitkey', '', error('bad mode value')},
		ModeMarker{'exoplicit implicit', '', error('not mode marker')},
	]
	for i, item in data {
		// dump(i)
		v := parse_mode_marker(item.attr) or {
			assert err == item.err
			continue
		}
		assert valid_mode_value(v) == true
		assert v == item.value
	}
}

struct InnerMarker {
	src    string
	result string
	err    IError
}

fn test_for_inner_tag_marker() ! {
	data := [InnerMarker{'', '', error('not inner tag marker')}, InnerMarker{'inner:0', '0', none},
		InnerMarker{'inner:12', '12', none},
		InnerMarker{'inner:private,true,14', 'private,true,14', none},
		InnerMarker{'inner:universal,true,14', 'universal,true,14', none},
		InnerMarker{'inner:invalid,true,14', '', error('Your first ext inner is not extended cls')}]
	for i, item in data {
		// dump(i)
		k, v := parse_inner_tag_marker(item.src) or {
			assert err == item.err
			continue
		}

		assert k == 'inner'
		assert v == item.result
	}
}

struct HasDefaultMarker {
	attr string
	err  IError
}

fn test_has_default_marker_parsing() ! {
	data := [
		HasDefaultMarker{'has_default', none},
		HasDefaultMarker{'  has_default  ', none},
		HasDefaultMarker{'', error('not has_default marker')},
		HasDefaultMarker{'has_default:', error('bad has_default marker')},
		HasDefaultMarker{'has_defaultaa', error('bad has_default marker')},
	]
	for item in data {
		s := parse_default_marker(item.attr) or {
			assert err == item.err
			continue
		}
		assert valid_default_marker(s) == true
	}
}

struct OptionalMarker {
	attr    string
	valid   bool
	present bool
	err     IError
}

fn test_optional_marker_parsing() ! {
	data := [
		// exactly matching key
		OptionalMarker{'optional', true, false, none},
		OptionalMarker{'optional:    present ', true, true, none},
		// matching key contains spaces is allowed
		OptionalMarker{'optional ', true, false, none},
		OptionalMarker{'      optional ', true, false, none},
		OptionalMarker{'optional:present ', true, true, none},
		// contains another key is not allowed
		OptionalMarker{'optional: true ', false, false, error('Non optional presence bit marker')},
		OptionalMarker{'optional-- ', false, false, error('bad optional key')},
		// this should not allowed
		OptionalMarker{'', false, false, error('not optional marker')},
		OptionalMarker{'optional_aaa', false, false, error('bad optional key')},
		OptionalMarker{'opt', false, false, error('not optional marker')},
		OptionalMarker{'xx_optional_ ', false, false, error('not optional marker')},
	]
	for i, item in data {
		// dump(i)
		key, prs := parse_optional_marker(item.attr) or {
			assert err == item.err
			continue
		}
		assert valid_optional_key(key) == item.valid
		assert valid_optional_present_bit_marker(prs) == item.present
	}
}

// Coverage for the `*_with_field_options` entry points and the helpers they
// lean on: `encode_with_field_options`, `decode_with_field_options`,
// `unwrap_with_field_options`, `Element.set_default_value`,
// `FieldOptions.install_default` and `new_key_default`. Every byte string below
// was measured on this tree.

// The element used across the table: UTF8String "hi", DER-encoded as
// `0c 02 68 69`.
const wrapped_object = Utf8String{
	value: 'hi'
}

struct EncodeWithFieldOptionsCase {
	// options string handed to FieldOptions.from_string
	opt  string
	want string
}

const encode_with_field_options_cases = [
	// No wrapping: plain DER of the UTF8String.
	EncodeWithFieldOptionsCase{
		opt:  ''
		want: '0c026869'
	},
	// [5] IMPLICIT UTF8String overwrites the tag with 0x85.
	EncodeWithFieldOptionsCase{
		opt:  'context_specific:5;implicit;inner:12'
		want: '85026869'
	},
	// [5] EXPLICIT UTF8String is constructed and holds the inner TLV.
	EncodeWithFieldOptionsCase{
		opt:  'context_specific:5;explicit;inner:0x0c'
		want: 'a5040c026869'
	},
	EncodeWithFieldOptionsCase{
		opt:  'application:4;implicit;inner:12'
		want: '44026869'
	},
	EncodeWithFieldOptionsCase{
		opt:  'private:4;explicit;inner:12'
		want: 'e4040c026869'
	},
]

fn test_encode_with_field_options_matches_the_plain_and_wrapped_forms() {
	for c in encode_with_field_options_cases {
		fo := FieldOptions.from_string(c.opt) or { FieldOptions{} }
		got := encode_with_field_options(wrapped_object, fo)!
		assert got.hex() == c.want, 'options "${c.opt}": ${got.hex()}, want ${c.want}'
	}
}

// NOTE: an `optional` field with a present bit of false encodes to nothing,
// but with the bit set to true it does not encode at all on this tree:
// `encode_with_rule` sees an `Optional` and calls `Optional.encode()`, which
// calls `encode_with_rule` again, so the process dies with an access violation.
// That path is deliberately not asserted here.
fn test_encode_with_field_options_drops_an_absent_optional() {
	fo := FieldOptions.from_string('optional')!
	got := encode_with_field_options(wrapped_object, fo)!
	assert got.len == 0, 'expected no bytes, got ${got.hex()}'
}

fn test_encode_with_field_options_skips_a_value_equal_to_its_default() {
	mut fo := FieldOptions.from_string('has_default')!
	el := Element(wrapped_object)
	el.set_default_value(mut fo, wrapped_object)!
	got := encode_with_field_options(wrapped_object, fo)!
	assert got.len == 0, 'value equal to the default should not be serialized, got ${got.hex()}'
}

fn test_encode_with_field_options_serializes_a_value_that_differs_from_its_default() {
	mut fo := FieldOptions.from_string('has_default')!
	el := Element(wrapped_object)
	el.set_default_value(mut fo, Utf8String.new('xx')!)!
	got := encode_with_field_options(wrapped_object, fo)!
	assert got.hex() == '0c026869', 'got ${got.hex()}'
}

fn test_encode_with_field_options_rejects_options_without_an_inner_tag() {
	// Built directly: `FieldOptions.from_string` refuses a wrapper without the
	// `inner` part up front, so this is the only way to reach the validator
	// inside `encode_with_field_options`.
	no_inner := FieldOptions{
		cls:    'context_specific'
		tagnum: 5
		mode:   'implicit'
	}
	encode_with_field_options(wrapped_object, no_inner) or {
		assert err.msg() == 'You provides incorrect inner number'
		return
	}
	assert false, 'wrapper options without an inner tag should have failed'
}

fn test_encode_with_field_options_rejects_wrapping_into_the_universal_class() {
	universal := FieldOptions{
		cls:    'universal'
		tagnum: 5
		mode:   'implicit'
		inner:  '12'
	}
	encode_with_field_options(wrapped_object, universal) or {
		assert err.msg() == 'Get unexpected fo.cls value'
		return
	}
	assert false, 'wrapping into the universal class should have failed'
}

fn test_decode_with_field_options_round_trips_the_wrapped_forms() {
	original := Element(wrapped_object)

	implicit_bytes := [u8(0x85), 0x02, 0x68, 0x69]
	got := decode_with_field_options(implicit_bytes, FieldOptions.from_string('context_specific:5;implicit;inner:12')!)!
	assert got.equal(original)

	explicit_bytes := [u8(0xa5), 0x04, 0x0c, 0x02, 0x68, 0x69]
	got2 := decode_with_field_options(explicit_bytes, FieldOptions.from_string('context_specific:5;explicit;inner:0x0c')!)!
	assert got2.equal(original)
}

fn test_decode_with_field_options_rejects_empty_bytes() {
	decode_with_field_options([]u8{}, FieldOptions.from_string('optional')!) or {
		assert err.msg() == 'Empty bytes'
		return
	}
	assert false, 'decode_with_field_options on empty bytes should have failed'
}

fn test_decode_with_field_options_builds_the_optional_placeholder() {
	implicit := FieldOptions.from_string('context_specific:5;implicit;inner:12;optional')!

	// The outer tag matches, so the optional is present and the parser
	// recovers the wrapped UTF8String.
	present := decode_with_field_options([u8(0x85), 0x02, 0x68, 0x69], implicit)!
	assert present.tag().tag_class() == .context_specific
	assert present.tag().tag_number() == 5

	// A non matching tag means the optional is absent: the placeholder is a
	// RawElement holding the expected tag with empty content.
	absent := decode_with_field_options([u8(0x02), 0x01, 0x05], implicit)!
	assert absent.tag().tag_class() == .context_specific
	assert absent.tag().tag_number() == 5
	assert absent.payload()!.len == 0, 'absent payload ${absent.payload()!.hex()}'
}

// NOTE: `decode_with_field_options` cannot be used for an unwrapped element:
// it calls `fo.wrapper_tag()` before it looks at `fo.cls == ''`, and that
// method errors on an empty class. `decode_with_options(bytes, '')` is the
// entry point that covers the plain case.
fn test_decode_with_field_options_rejects_empty_options() {
	got := decode_with_field_options([u8(0x0c), 0x02, 0x68, 0x69], FieldOptions{}) or {
		assert err.msg() == 'You cant build wrapper tag from empty string'
		return
	}
	assert false, 'got ${got.tag().tag_number()} where an error was expected'
}

fn test_unwrap_with_field_options_reverses_the_wrapping() {
	original := Element(wrapped_object)

	implicit := FieldOptions.from_string('context_specific:5;implicit;inner:12')!
	wrapped_implicit := decode(encode_with_field_options(wrapped_object, implicit)!)!
	assert wrapped_implicit.unwrap_with_field_options(implicit)!.equal(original)

	explicit := FieldOptions.from_string('context_specific:5;explicit;inner:0x0c')!
	wrapped_explicit := decode(encode_with_field_options(wrapped_object, explicit)!)!
	assert wrapped_explicit.unwrap_with_field_options(explicit)!.equal(original)
}

fn test_unwrap_with_field_options_leaves_an_unwrapped_element_alone() {
	// An empty `cls` means no unwrapping, so the element comes back as is.
	el := decode([u8(0x0c), 0x02, 0x68, 0x69])!
	assert el.unwrap_with_field_options(FieldOptions{})!.equal(el)
}

fn test_unwrap_with_field_options_rejects_a_universal_element() {
	el := decode([u8(0x0c), 0x02, 0x68, 0x69])!
	fo := FieldOptions.from_string('context_specific:5;implicit;inner:12')!
	// A UTF8String is universal, and unwrapping only applies to wrapped elements.
	el.unwrap_with_field_options(fo) or {
		assert err.msg() == 'you cant unwrap universal element'
		return
	}
	assert false, 'unwrapping a universal element should have failed'
}

// ---------------------------------------------------------------------------
// default value plumbing
// ---------------------------------------------------------------------------

fn test_set_default_value_installs_a_value_with_a_matching_tag() {
	mut fo := FieldOptions.from_string('has_default')!
	el := Element(wrapped_object)
	el.set_default_value(mut fo, wrapped_object)!
	assert fo.default_value != none
	installed := fo.default_value or { Element(Null{}) }
	assert installed.equal(el)
}

fn test_set_default_value_rejects_a_value_with_another_tag() {
	mut fo := FieldOptions.from_string('has_default')!
	el := Element(wrapped_object)
	el.set_default_value(mut fo, Integer.from_int(1)) or {
		assert err.msg() == 'unmatching tag of default value'
		return
	}
	assert false, 'a default value with a different tag should have failed'
}

fn test_set_default_value_requires_the_has_default_flag() {
	mut fo := FieldOptions{}
	el := Element(wrapped_object)
	el.set_default_value(mut fo, wrapped_object) or {
		assert err.msg() == 'you can not install default value when has_default being not set'
		return
	}
	assert false, 'installing a default without has_default should have failed'
}

fn test_install_default_fills_the_optional_default_value_field() {
	mut fo := FieldOptions.from_string('has_default')!
	fo.install_default(wrapped_object, false)!
	installed := fo.default_value or { Element(Null{}) }
	assert installed.equal(Element(wrapped_object))
}

fn test_install_default_rejects_options_without_the_has_default_flag() {
	mut fo := FieldOptions{}
	fo.install_default(wrapped_object, false) or {
		assert err.msg() == 'you can not install default value when has_default being not set'
		return
	}
	assert false, 'install_default without has_default should have failed'
}

fn test_install_default_refuses_to_replace_a_value_without_force() {
	mut fo := FieldOptions.from_string('has_default')!
	fo.install_default(wrapped_object, false)!
	mut rejected := false
	fo.install_default(Utf8String.new('xx')!, false) or {
		rejected = true
		assert err.msg() == 'set force to overide'
	}
	assert rejected, 'a second install_default without force should have failed'
	unchanged := fo.default_value or { Element(Null{}) }
	assert unchanged.equal(Element(wrapped_object))

	fo.install_default(Utf8String.new('xx')!, true)!
	installed := fo.default_value or { Element(Null{}) }
	assert installed.equal(Element(Utf8String.new('xx')!))
}

// ---------------------------------------------------------------------------
// new_key_default
// ---------------------------------------------------------------------------

fn test_new_key_default_returns_an_empty_usable_map() {
	keys := new_key_default()
	assert keys.len == 0, 'a fresh KeyDefault should be empty, got ${keys.len}'

	mut filled := new_key_default()
	filled['a'] = Integer.from_int(1)
	filled['b'] = Integer.from_int(2)
	assert filled.len == 2, 'filled KeyDefault has ${filled.len} entries'
	assert filled['a'].equal(Integer.from_int(1))
	assert filled['b'].equal(Integer.from_int(2))
}
