import x.encoding.asn1

// This example test taken from https://en.wikipedia.org/wiki/ASN.1#Example_encoded_in_DER
// for testing public api of the `x.encoding.asn1` module.

// FooQuestion ::= SEQUENCE {
//      trackingNumber INTEGER(0..199),
//      question       IA5String
// }

// Instance of FooQuestion
// myQuestion FooQuestion ::= {
//    trackingNumber     5,
//    question           "Anybody there?"
// }

// Below is the data structure shown above as myQuestion encoded in DER format
// (all numbers are in hexadecimal):
// 30 13 02 01 05 16 0e 41 6e 79 62 6f 64 79 20 74 68 65 72 65 3f

// Above schema can be represented in v struct,
struct FooQuestion {
	tracking_number asn1.Integer
	question        asn1.IA5String
}

// To be supported as an Element by this module, your FooQuestion should fullfills
// required method of Element interface by providing `tag()` and `payload()` methods.
fn (foo FooQuestion) tag() asn1.Tag {
	return asn1.default_sequence_tag
}

fn (foo FooQuestion) payload() ![]u8 {
	mut out := []u8{}

	out << asn1.encode(foo.tracking_number)!
	out << asn1.encode(foo.question)!

	return out
}

// FooQuestion.decode is a routine decoder from bytes into FooQuestion.
fn FooQuestion.decode(bytes []u8) !FooQuestion {
	// decode the bytes, and check for sequence tag
	elem := asn1.decode(bytes)!
	assert elem.tag().equal(asn1.default_sequence_tag)

	// turn into Sequence
	seq := elem.into_object[asn1.Sequence]()!
	// get the fields, ie, arrays of Element
	fields := seq.fields()

	// turns the every sequence's fields into desired object
	trk_num := fields[0].into_object[asn1.Integer]()!
	question := fields[1].into_object[asn1.IA5String]()!

	foo := FooQuestion{
		tracking_number: trk_num
		question:        question
	}
	return foo
}

fn test_asn1_public_api_usage() ! {
	expected_foo := [u8(0x30), 0x13, 0x02, 0x01, 0x05, 0x16, 0x0e, 0x41, 0x6e, 0x79, 0x62, 0x6f,
		0x64, 0x79, 0x20, 0x74, 0x68, 0x65, 0x72, 0x65, 0x3f]

	foo_question := FooQuestion{
		tracking_number: asn1.Integer.from_int(5)
		question:        asn1.IA5String.new('Anybody there?')!
	}

	foo_encoded := asn1.encode(foo_question)!
	assert foo_encoded == expected_foo

	// decode back
	foo_decoded := FooQuestion.decode(expected_foo)!
	assert foo_decoded.tracking_number.as_i64()! == 5
	assert foo_decoded.question.value == 'Anybody there?'
}

fn test_integer_decodes_full_i64_range() ! {
	for value in [min_i64, max_i64] {
		encoded := asn1.encode(asn1.Integer.from_i64(value))!
		decoded := asn1.decode(encoded)! as asn1.Integer
		assert decoded.as_i64()! == value
		assert decoded.as_bigint()!.str() == value.str()
	}
}

fn test_integer_checks_sign_bytes_at_and_above_i64_width() ! {
	for width in [8, 9] {
		for sign in [u8(0), 0xff] {
			mut encoded := [u8(0x02), u8(width)]
			encoded << []u8{len: width, init: sign}
			if _ := asn1.decode(encoded) {
				assert false, 'accepted redundant sign bytes in ${encoded}'
			}
		}
	}
	for encoded in [
		[u8(0x02), 9, 0, 0x80, 0, 0, 0, 0, 0, 0, 0],
		[u8(0x02), 9, 0xff, 0x7f, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff],
	] {
		decoded := asn1.decode(encoded)! as asn1.Integer
		assert asn1.encode(decoded)! == encoded
		if _ := decoded.as_i64() {
			assert false, 'accepted an out-of-range i64'
		}
	}
}

fn test_enumerated_round_trip() ! {
	assert asn1.encode(asn1.Enumerated.new(1))! == [u8(0x0a), 1, 1]
	assert asn1.encode(asn1.Enumerated.new(128))! == [u8(0x0a), 2, 0, 0x80]
	for value in [min_int, -1, 0, max_int] {
		encoded := asn1.encode(asn1.Enumerated.new(value))!
		decoded := asn1.decode(encoded)! as asn1.Enumerated
		assert decoded.value == value
	}
}

fn test_enumerated_rejects_values_outside_int_range() {
	mut encoded := [u8(0x0a), u8(sizeof(int) + 1), 1]
	encoded << []u8{len: int(sizeof(int))}
	for data in [encoded, [u8(0x0a), 9, 1, 0, 0, 0, 0, 0, 0, 0, 5]] {
		if _ := asn1.decode(data) {
			assert false, 'accepted oversized ENUMERATED'
		} else {
			assert err.msg() == 'integer too large'
		}
	}
}

fn test_integer_equality_includes_sign_across_representations() ! {
	negative := asn1.Integer.from_string('-5')!
	positive := asn1.Integer.from_string('5')!
	assert !negative.equal(positive)
	assert negative.equal(asn1.Integer.from_i64(-5))
	assert positive.equal(asn1.Integer.from_i64(5))
	assert !asn1.Integer.from_i64(-5).equal(asn1.Integer.from_string('251')!)
	assert !asn1.Integer.from_string('9223372036854775808')!.equal(asn1.Integer.from_string('-9223372036854775808')!)
}
