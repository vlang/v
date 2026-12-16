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

// Coverage for the rarely used wrapper types of this module: `Choice`,
// `Optional`, `Enumerated`, `GeneralString`, `AnyDefinedBy`,
// `ApplicationElement` and `PrivateELement`. All expected values were measured
// on this tree from hand-built inputs.

const integer_five_payload = [u8(0x05)]
const sample_content = [u8(1)]

// ---------------------------------------------------------------------------
// CHOICE
// ---------------------------------------------------------------------------

fn choice_cases() []Element {
	return [Element(Integer.from_int(5)), Element(Integer.from_int(6))]
}

fn test_choice_delegates_tag_and_payload_to_the_chosen_element() {
	el := Integer.from_int(5)
	c := Choice.new(el, choice_cases())!
	assert c.tag().equal(el.tag())
	assert c.tag().tag_number() == int(TagType.integer)
	assert c.tag().tag_class() == .universal
	assert c.payload()! == integer_five_payload, 'payload ${c.payload()!.hex()}'
}

fn test_choice_new_rejects_an_empty_choices_list() {
	Choice.new(Integer.from_int(5), []Element{}) or {
		assert err.msg() == 'bad choices list'
		return
	}
	assert false, 'Choice.new with an empty choices list should have failed'
}

fn test_choice_new_rejects_a_chosen_element_outside_the_choices() {
	Choice.new(Integer.from_int(99), choice_cases()) or {
		assert err.msg() == 'choosen element not within choices list'
		return
	}
	assert false, 'Choice.new with a chosen element outside the list should have failed'
}

fn test_choice_new_rejects_a_choices_list_with_duplicate_entries() {
	duplicates := [Element(Integer.from_int(5)), Element(Integer.from_int(5))]
	Choice.new(Integer.from_int(5), duplicates) or {
		assert err.msg() == 'multiples element within choices matching with choosen element'
		return
	}
	assert false, 'Choice.new with duplicates should have failed'
}

fn test_choice_set_size_bounds_the_choices_list() {
	mut c := Choice.new(Integer.from_int(5), choice_cases())!
	c.set_size(2)!

	c.set_size(256) or {
		assert err.msg() == 'Your size exceed max_choices_size'
		return
	}
	assert false, 'set_size(256) should have been rejected'
}

fn test_choice_set_size_rejects_a_size_smaller_than_the_list() {
	mut c := Choice.new(Integer.from_int(5), choice_cases())!
	c.set_size(1) or {
		assert err.msg() == 'Your choices list exceed size'
		return
	}
	assert false, 'set_size(1) on a two entry list should have been rejected'
}

fn test_choice_choose_swaps_the_chosen_element_within_the_list() {
	mut c := Choice.new(Integer.from_int(5), choice_cases())!
	c.choose(Integer.from_int(6))!
	assert c.payload()! == [u8(0x06)], 'payload after choose: ${c.payload()!.hex()}'

	c.choose(Integer.from_int(7)) or {
		assert err.msg() == 'element not within choices'
		return
	}
	assert false, 'choose() with an element outside the list should have failed'
}

// ---------------------------------------------------------------------------
// OPTIONAL
// ---------------------------------------------------------------------------

fn test_optional_delegates_tag_and_payload_to_the_wrapped_element() {
	el := Integer.from_int(5)
	opt := Optional.new(el, true)!
	assert opt.tag().equal(el.tag())
	assert opt.tag().tag_number() == int(TagType.integer)
	assert opt.payload()! == integer_five_payload, 'payload ${opt.payload()!.hex()}'
}

fn test_optional_new_rejects_a_nested_optional() {
	inner := Optional.new(Integer.from_int(5), true)!
	Optional.new(inner, true) or {
		assert err.msg() == 'recursive optional is not allowed'
		return
	}
	assert false, 'Optional.new of an Optional should have failed'
}

fn test_optional_set_present_bit_then_recovers_the_underlying_element() {
	mut opt := Optional.new(Integer.from_int(5), false)!
	opt.set_present_bit(true)
	// The payload survives the trip through tag/content and parses back.
	el := opt.into_element()!
	assert el.equal(Integer.from_int(5))
	obj := opt.into_object[Integer]()!
	assert obj.as_i64()! == 5
}

fn test_optional_into_object_rejects_a_type_the_element_does_not_hold() {
	opt := Optional.new(Integer.from_int(5), true)!
	opt.into_object[Null]() or {
		assert err.msg() == 'Element el does not holding T}'
		return
	}
	assert false, 'into_object[Null] on an Integer should have failed'
}

// ---------------------------------------------------------------------------
// ENUMERATED
// ---------------------------------------------------------------------------

struct EnumeratedPayloadCase {
	value int
	want  string
}

// NOTE: these payloads are what this tree produces, not the DER encoding of the
// value. `Enumerated.payload_with_rule` writes
// `u8(e.value >> u32(n - 1 - j) * 8)`; here the `* 8` binds to the shift result
// rather than to the shift amount, so every content octet comes out scaled by
// eight. The values below record that behaviour rather than correcting it.
const enumerated_payload_cases = [
	EnumeratedPayloadCase{
		value: 2
		want:  '10'
	},
	EnumeratedPayloadCase{
		value: -1
		want:  'f8'
	},
	EnumeratedPayloadCase{
		value: 200
		want:  '2040'
	},
	EnumeratedPayloadCase{
		value: 256
		want:  '0000'
	},
	EnumeratedPayloadCase{
		value: 300
		want:  'b060'
	},
]

fn test_enumerated_carries_the_universal_tag_ten_in_primitive_form() {
	e := Enumerated.new(2)
	assert e.tag().tag_number() == int(TagType.enumerated)
	assert e.tag().tag_class() == .universal
	assert !e.tag().is_constructed()
	assert e.value == 2
}

fn test_enumerated_payload_matches_the_current_tree() {
	for c in enumerated_payload_cases {
		e := Enumerated.new(c.value)
		got := e.payload()!
		assert got.hex() == c.want, 'Enumerated(${c.value}).payload(): ${got.hex()}, want ${c.want}'
	}
}

fn test_enumerated_str_formats_the_value() {
	assert '${Enumerated.new(2)}' == 'Enumerated (2)'
	assert '${Enumerated.new(-5)}' == 'Enumerated (-5)'
}

// ---------------------------------------------------------------------------
// GENERALSTRING
// ---------------------------------------------------------------------------

fn test_generalstring_round_trips_ascii_content() {
	g := GeneralString.new('Hello')!
	assert g.tag().tag_number() == int(TagType.generalstring)
	assert g.tag().tag_class() == .universal
	assert g.payload()! == 'Hello'.bytes(), 'payload ${g.payload()!.hex()}'
}

fn test_generalstring_new_rejects_non_ascii_content() {
	GeneralString.new('héllo') or {
		assert err.msg() == 'GeneralString: contains non-ascii chars'
		return
	}
	assert false, 'GeneralString.new with non-ascii content should have failed'
}

fn test_generalstring_str_marks_an_empty_value() {
	assert '${GeneralString.new('Hello')!}' == 'GeneralString (Hello)'
	assert '${GeneralString.new('')!}' == 'GeneralString (<empty>)'
}

// ---------------------------------------------------------------------------
// ANY DEFINED BY
// ---------------------------------------------------------------------------

fn test_any_defined_by_delegates_tag_and_payload_to_its_params() {
	empty := AnyDefinedBy.new(Null{})
	assert empty.tag().tag_number() == int(TagType.null)
	assert empty.payload()!.len == 0, 'payload ${empty.payload()!.hex()}'

	filled := AnyDefinedBy.new(Integer.from_int(5))
	assert filled.tag().tag_number() == int(TagType.integer)
	assert filled.payload()! == integer_five_payload, 'payload ${filled.payload()!.hex()}'
}

// ---------------------------------------------------------------------------
// APPLICATION and PRIVATE class
// ---------------------------------------------------------------------------

fn test_application_element_new_keeps_tag_and_content() {
	tag := Tag.new(.application, true, 4)!
	app := ApplicationElement.new(tag, [u8(1), 2])!
	assert app.tag().equal(tag)
	assert app.tag().tag_class() == .application
	assert app.tag().tag_number() == 4
	assert app.tag().is_constructed()
	assert app.payload()! == [u8(1), 2], 'payload ${app.payload()!.hex()}'
}

fn test_application_element_new_rejects_a_tag_of_another_class() {
	ApplicationElement.new(Tag.new(.private, true, 4)!, sample_content) or {
		assert err.msg() == 'Your tag is not .application'
		return
	}
	assert false, 'ApplicationElement.new with a private tag should have failed'
}

fn test_application_element_from_element_wraps_in_both_modes() {
	el := Integer.from_int(5)

	implicit := ApplicationElement.from_element(el, 4, .implicit)!
	assert implicit.tag().tag_class() == .application
	assert implicit.tag().tag_number() == 4
	// IMPLICIT inherits the constructed bit of the wrapped INTEGER, so it stays primitive.
	assert !implicit.tag().is_constructed()
	assert implicit.payload()! == integer_five_payload, 'implicit payload ${implicit.payload()!.hex()}'

	explicit := ApplicationElement.from_element(el, 4, .explicit)!
	assert explicit.tag().tag_class() == .application
	assert explicit.tag().tag_number() == 4
	// EXPLICIT is always constructed and holds the whole TLV of the inner element.
	assert explicit.tag().is_constructed()
	assert explicit.payload()! == [u8(0x02), 0x01, 0x05], 'explicit payload ${explicit.payload()!.hex()}'
}

fn test_private_element_new_keeps_tag_and_content() {
	tag := Tag.new(.private, true, 4)!
	prv := PrivateELement.new(tag, [u8(3), 4])!
	assert prv.tag().equal(tag)
	assert prv.tag().tag_class() == .private
	assert prv.tag().tag_number() == 4
	assert prv.payload()! == [u8(3), 4], 'payload ${prv.payload()!.hex()}'
}

fn test_private_element_new_rejects_a_tag_of_another_class() {
	PrivateELement.new(Tag.new(.application, true, 4)!, sample_content) or {
		assert err.msg() == 'Your tag is not private'
		return
	}
	assert false, 'PrivateELement.new with an application tag should have failed'
}

fn test_private_element_from_element_implicit_keeps_the_inner_content() {
	prv := PrivateELement.from_element(Integer.from_int(5), 4, .implicit)!
	assert prv.tag().tag_class() == .private
	assert prv.tag().tag_number() == 4
	assert !prv.tag().is_constructed()
	assert prv.payload()! == integer_five_payload, 'payload ${prv.payload()!.hex()}'
}

// ---------------------------------------------------------------------------
// Tag.universal_tag_type
// ---------------------------------------------------------------------------

fn test_universal_tag_type_maps_the_known_numbers() {
	// Mixed-type arrays are not expressible, so each pair is spelled out.
	assert Tag.new(.universal, false, 1)!.universal_tag_type()! == .boolean
	assert Tag.new(.universal, false, 2)!.universal_tag_type()! == .integer
	assert Tag.new(.universal, false, 5)!.universal_tag_type()! == .null
	assert Tag.new(.universal, false, 10)!.universal_tag_type()! == .enumerated
	assert Tag.new(.universal, false, 12)!.universal_tag_type()! == .utf8string
	assert Tag.new(.universal, true, 16)!.universal_tag_type()! == .sequence
	assert Tag.new(.universal, true, 17)!.universal_tag_type()! == .set
	assert Tag.new(.universal, false, 22)!.universal_tag_type()! == .ia5string
	assert Tag.new(.universal, false, 26)!.universal_tag_type()! == .visiblestring
	assert Tag.new(.universal, false, 27)!.universal_tag_type()! == .generalstring
}

fn test_universal_tag_type_rejects_other_classes_and_reserved_numbers() {
	private_tag := Tag.new(.private, false, 5)!
	if _ := private_tag.universal_tag_type() {
		assert false, 'universal_tag_type on a private tag should have failed'
	} else {
		assert err.msg() == 'Not universal class type'
	}

	// 15 sits inside the reserved gap of the universal table.
	reserved := Tag.new(.universal, false, 15)!
	reserved.universal_tag_type() or {
		assert err.msg() == 'reserved or unknonw number'
		return
	}
	assert false, 'universal_tag_type on tag 15 should have failed'
}

// ---------------------------------------------------------------------------
// Size limits
// ---------------------------------------------------------------------------

fn test_sequence_set_size_accepts_and_rejects() {
	mut seq := Sequence.new()!
	seq.set_size(4)!
	assert seq.size == 4, 'sequence size ${seq.size}'

	seq.set_size(0) or {
		assert err.msg() == 'provides with correct limit'
		return
	}
	assert false, 'Sequence.set_size(0) should have failed'
}

fn test_set_set_size_accepts_and_rejects() {
	mut set := Set.new()!
	set.set_size(4)!
	assert set.size == 4, 'set size ${set.size}'

	set.set_size(-1) or {
		assert err.msg() == 'provides the correct size'
		return
	}
	assert false, 'Set.set_size(-1) should have failed'
}

// ---------------------------------------------------------------------------
// SEQUENCE OF conversions
// ---------------------------------------------------------------------------

fn test_is_sequence_of_checks_every_field() {
	seq := Sequence.from_list([Element(Integer.from_int(5)), Element(Integer.from_int(6))])!
	assert seq.is_sequence_of[Integer]()
	assert !seq.is_sequence_of[Null]()

	// An empty field list vacuously satisfies the check.
	empty := Sequence.new()!
	assert empty.is_sequence_of[Integer]()
}

// NOTE: `into_sequence_of` opens with `if seq.is_sequence_of[T]() { return
// error(...) }`, so it refuses exactly the sequences it is meant to convert.
// The assertions below record that current behaviour.
fn test_into_sequence_of_currently_rejects_a_matching_sequence() {
	seq := Sequence.from_list([Element(Integer.from_int(5)), Element(Integer.from_int(6))])!
	if _ := seq.into_sequence_of[Integer]() {
		assert false, 'into_sequence_of[T] on a SequenceOf[T] should have failed on this tree'
	} else {
		assert err.msg() == 'This sequence is not SequenceOf[T]'
	}

	empty := Sequence.new()!
	empty.into_sequence_of[Integer]() or {
		assert err.msg() == 'This sequence is not SequenceOf[T]'
		return
	}
	assert false, 'into_sequence_of[T] on an empty sequence should have failed on this tree'
}

// ---------------------------------------------------------------------------
// RawElement inner_element
// ---------------------------------------------------------------------------

fn test_raw_element_inner_element_round_trips_an_implicit_wrapper() {
	el := Integer.from_int(5)
	raw := RawElement.from_element(el, .context_specific, 5, .implicit)!
	inner := raw.inner_element()!
	assert inner.equal(el)
	assert raw.payload()! == integer_five_payload, 'content ${raw.payload()!.hex()}'
}

fn test_raw_element_inner_element_round_trips_an_explicit_wrapper() {
	el := Integer.from_int(5)
	raw := RawElement.from_element(el, .context_specific, 5, .explicit)!
	inner := raw.inner_element()!
	assert inner.equal(el)
	assert raw.payload()! == [u8(0x02), 0x01, 0x05], 'content ${raw.payload()!.hex()}'
}

fn test_raw_element_inner_element_requires_a_tag_and_a_non_universal_class() {
	plain := RawElement.new(Tag.new(.private, false, 3)!, sample_content)!
	assert plain.inner_tag() == none
	if _ := plain.inner_element() {
		assert false, 'inner_element without an inner_tag should have failed'
	} else {
		assert err.msg() == 'You dont set an inner_tag'
	}

	universal := RawElement.new(Tag.new(.universal, false, 2)!, sample_content)!
	universal.inner_element() or {
		assert err.msg() == 'inner element from universal class is not availables'
		return
	}
	assert false, 'inner_element on a universal element should have failed'
}

fn test_raw_element_new_rejects_a_constructed_universal_tag_that_is_not_a_sequence() {
	if _ := RawElement.new(Tag.new(.universal, true, 4)!, sample_content) {
		assert false, 'RawElement.new with a constructed universal OCTET STRING tag should have failed'
	} else {
		assert err.msg() == 'unexpected_tag_value required sequence or set number'
	}

	// The same number in primitive form is accepted as a plain raw element.
	RawElement.new(Tag.new(.universal, false, 4)!, sample_content) or {
		assert false, 'RawElement.new with a primitive universal tag failed: ${err.msg()}'
		return
	}
}
