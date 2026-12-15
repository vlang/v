module protobuf

// must_scalar returns the ProtoScalar `name` resolves to, failing if it does not.
fn must_scalar(name string) ProtoScalar {
	return scalar_by_name(name) or { panic('no scalar named ${name}') }
}

fn test_scalar_by_name_covers_the_schema_vocabulary() {
	assert must_scalar('bool') == .boolean
	assert must_scalar('boolean') == .boolean
	assert must_scalar('int32') == .int32
	assert must_scalar('int64') == .int64
	assert must_scalar('uint32') == .uint32
	assert must_scalar('uint64') == .uint64
	assert must_scalar('sint32') == .sint32
	assert must_scalar('sint64') == .sint64
	assert must_scalar('fixed32') == .fixed32
	assert must_scalar('sfixed32') == .sfixed32
	assert must_scalar('fixed64') == .fixed64
	assert must_scalar('sfixed64') == .sfixed64
	assert must_scalar('float') == .float32
	assert must_scalar('double') == .float64
	// not scalars: the generator must not confuse these for numbers
	for name in ['bytes', 'string', 'nonsense'] {
		if scalar_by_name(name) != none {
			assert false, '${name} must not resolve to a scalar'
		}
	}
}

fn test_scalar_wire_types_match_the_spec() {
	assert ProtoScalar.boolean.wire_type() == .varint
	assert ProtoScalar.int32.wire_type() == .varint
	assert ProtoScalar.int64.wire_type() == .varint
	assert ProtoScalar.uint32.wire_type() == .varint
	assert ProtoScalar.uint64.wire_type() == .varint
	assert ProtoScalar.sint32.wire_type() == .varint
	assert ProtoScalar.sint64.wire_type() == .varint
	assert ProtoScalar.fixed32.wire_type() == .fixed32
	assert ProtoScalar.sfixed32.wire_type() == .fixed32
	assert ProtoScalar.float32.wire_type() == .fixed32
	assert ProtoScalar.fixed64.wire_type() == .fixed64
	assert ProtoScalar.sfixed64.wire_type() == .fixed64
	assert ProtoScalar.float64.wire_type() == .fixed64
}

fn test_error_messages_name_the_module_and_position() {
	// The byte offset is the only way to locate a problem inside a nested
	// payload, so every message has to carry it.
	eof := unexpected_eof_at(42, 4, 1)
	assert eof.msg() == 'protobuf: unexpected end of input at pos 42: need 4 bytes, have 1'

	bad := malformed_at(7, 'tag is zero')
	assert bad.msg() == 'protobuf: malformed at pos 7: tag is zero'

	wt := unknown_wire_type(3, 6)
	assert wt.msg() == 'protobuf: unknown wire type 6 at pos 3'

	depth := max_depth_exceeded(11, 100)
	assert depth.msg() == 'protobuf: message nesting deeper than 100 at pos 11'

	length := max_length_exceeded(5, 1 << 40, 1024)
	assert length.msg().contains('exceeds the 1024 byte limit')

	utf8 := invalid_utf8_at(9)
	assert utf8.msg() == 'protobuf: string field at pos 9 is not valid UTF-8'

	unknown := unknown_field_at(13, 77)
	assert unknown.msg() == 'protobuf: unknown field number 77 at pos 13'

	group := group_unsupported_at(17, 5)
	assert group.msg() == 'protobuf: group field 5 at pos 17 is not supported'

	mismatch := wire_type_mismatch(2, .varint, .length_delimited)
	assert mismatch.msg() ==
		'protobuf: field 2 cannot be read as wire type length_delimited, expected varint'

	missing := MissingFieldError{ name: 'query' }
	assert missing.msg() == 'protobuf: required field `query` is missing'
}

fn test_errors_are_pattern_matchable() {
	// The point of typed errors: a caller can branch on the kind without
	// matching on message text.
	handlers := fn (e IError) string {
		if e is UnexpectedEofError {
			return 'truncated'
		} else if e is WireTypeMismatchError {
			return 'mismatch'
		}
		return 'other'
	}
	assert handlers(unexpected_eof_at(0, 2, 0)) == 'truncated'
	assert handlers(wire_type_mismatch(1, .varint, .fixed32)) == 'mismatch'
	assert handlers(malformed_at(0, 'x')) == 'other'
}
