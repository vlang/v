import crypto.pem { Block, decode, decode_only }

// https://github.com/vlang/v/issues/30690
// A block with an empty body could not be decoded, not even the encoder's own output.

fn test_decode_encoded_empty_block() {
	original := Block.new('TEST')
	encoded := original.encode() or {
		assert false, 'encode failed'
		return
	}
	block, rest := decode(encoded) or {
		assert false, 'decode of `${encoded}` failed'
		return
	}
	assert block == original
	assert block.data.len == 0
	assert rest == ''
	assert decode_only(encoded) or { Block{} } == original
}

fn test_decode_encoded_empty_block_with_crlf() {
	original := Block.new('TEST')
	encoded := original.encode(line_ending: '\r\n') or {
		assert false, 'encode failed'
		return
	}
	block := decode_only(encoded) or {
		assert false, 'decode_only failed'
		return
	}
	assert block == original
}

fn test_decode_end_line_right_after_begin_line() {
	block, rest := decode('-----BEGIN TEST-----\n-----END TEST-----\nrest') or {
		assert false, 'decode failed'
		return
	}
	assert block.block_type == 'TEST'
	assert block.headers.len == 0
	assert block.data.len == 0
	assert rest == '\nrest'
}

fn test_decode_end_line_right_after_crlf_begin_line() {
	block := decode_only('-----BEGIN TEST-----\r\n-----END TEST-----\r\n') or {
		assert false, 'decode_only failed'
		return
	}
	assert block.block_type == 'TEST'
	assert block.data.len == 0
}

fn test_decode_non_empty_body_is_unchanged() {
	block, rest := decode('-----BEGIN TEST-----\nQUJD\n-----END TEST-----\nrest') or {
		assert false, 'decode failed'
		return
	}
	assert block.data == 'ABC'.bytes()
	assert rest == '\nrest'
}

// https://github.com/vlang/v/issues/30692
// A body with characters outside the base64 alphabet, or without its padding,
// was decoded to corrupt or truncated bytes instead of being rejected.

const invalid_bodies = [
	'SGVsbG8sIFBF!SE=', // a character outside the alphabet
	'SGVsbG8sIFBFTSE', // padding removed
	'SGVsbG8sIFBFTS', // padding removed, two characters short
	'SGVsbG8sIFBFT', // a length that no padding can complete
	'SGVsbG8sIFBFTSE==', // one padding character too many
	'SGVs=G8sIFBFTSE=', // padding in the middle
	'QQ==QUJD', // data after the padding
	'QUJ=D===', // a data character between padding characters
	'====', // only padding
	'QUJD\vQUJD', // whitespace that PEM does not skip
	'SGVsbG8s-_BFTSE=', // the URL-safe alphabet
]

fn test_invalid_base64_body_is_rejected() {
	for body in invalid_bodies {
		input := '-----BEGIN TEST-----\n${body}\n-----END TEST-----\n'
		if _, _ := decode(input) {
			assert false, 'decode should return `none` for the body `${body}`'
		}
		if _ := decode_only(input) {
			assert false, 'decode_only should return `none` for the body `${body}`'
		}
	}
}

fn test_invalid_base64_after_headers_is_rejected() {
	input := '-----BEGIN TEST-----\nProc-Type: 4,ENCRYPTED\n\nQUJD!\n-----END TEST-----\n'
	if _ := decode_only(input) {
		assert false, 'decode_only should return `none` for an invalid body after headers'
	}
}

fn test_valid_base64_bodies_are_decoded() {
	valid := {
		'SGVsbG8sIFBFTSE=':       'Hello, PEM!'
		'SGVsbG8sIFBFTSEh':       'Hello, PEM!!'
		'SGVsbG8sIFBFTQ==':       'Hello, PEM'
		'SGVs\nbG8s\nIFBF\nTSE=': 'Hello, PEM!'
		'SGVsbG8s\r\nIFBFTSE=':   'Hello, PEM!'
		' SGVs bG8s\tIFBF TSE= ': 'Hello, PEM!'
		'+/+/':                   [u8(0xfb), 0xff, 0xbf].bytestr()
	}
	for body, expected in valid {
		input := '-----BEGIN TEST-----\n${body}\n-----END TEST-----\n'
		block := decode_only(input) or {
			assert false, 'decode_only failed for the body `${body}`'
			return
		}
		assert block.data == expected.bytes()
	}
}

fn test_long_body_round_trip() {
	mut original := Block.new('TEST')
	for i in 0 .. 1000 {
		original.data << u8(i * 7)
	}
	for length in [1000, 64, 31, 3] {
		encoded := original.encode(line_length: length, line_ending: '\r\n') or {
			assert false, 'encode failed'
			return
		}
		assert decode_only(encoded) or { Block{} } == original
	}
}

const folded_header_body = 'Hello, PEM!'
const decoded_body = 'ABCDEF'
// The comparisons only read these fixture bytes.
const decoded_body_bytes = unsafe { decoded_body.str.vbytes(decoded_body.len) }

fn test_encoded_folded_headers_round_trip_with_lf_and_crlf() {
	// Encoding only reads the body.
	data := unsafe { folded_header_body.str.vbytes(folded_header_body.len) }
	original := Block{
		block_type: 'TEST'
		headers:    {
			'Proc-Type': ['4,ENCRYPTED']
			'Key-Info':  ['DES-ECB,RSA-MD2,9FD3AAD2F2691B9A']
		}
		data:       data
	}
	for ending in ['\n', '\r\n'] {
		for width in [16, 32] {
			encoded := original.encode(line_length: width, line_ending: ending) or {
				panic(err)
			}
			block, rest := decode(encoded + '\nremaining') or {
				assert false, 'decode failed for ${ending.bytes()} and width ${width}'
				return
			}
			assert block == original
			assert rest == '\nremaining'
			assert decode_only(encoded) or { Block{} } == original
		}
	}
}

fn test_lf_header_separator_precedes_crlf_blank_lines_in_body() {
	block := decode_only('-----BEGIN TEST-----\nProc-Type: 4,ENCRYPTED\n\nQUJD\r\n\r\nREVG\n-----END TEST-----\n') or {
		assert false, 'decode_only failed'
		return
	}
	assert block.headers == {
		'Proc-Type': ['4,ENCRYPTED']
	}
	assert block.data == decoded_body_bytes
}

fn test_crlf_folded_headers_do_not_bypass_body_validation() {
	input := '-----BEGIN TEST-----\r\nKey-Info: DES-ECB,RSA-MD2,\r\n  9FD3AAD2F2691B9A\r\n\r\nQUJD!\r\n-----END TEST-----\r\n'
	if _ := decode_only(input) {
		assert false, 'invalid base64 after folded headers must be rejected'
	}
}

fn test_blank_lines_in_headerless_body_with_lf_and_crlf() {
	for ending in ['\n', '\r\n'] {
		input := '-----BEGIN TEST-----${ending}QUJD${ending}${ending}REVG${ending}-----END TEST-----${ending}'
		block, rest := decode(input) or {
			assert false, 'decode failed for headerless body with ${ending.bytes()}'
			return
		}
		assert block.headers.len == 0
		assert block.data == decoded_body_bytes
		assert rest == ending
	}
}

fn test_crlf_body_blank_line_does_not_extend_an_inline_header() {
	input := '-----BEGIN TEST-----\r\nProc-Type: 4,ENCRYPTED\r\nQUJD\r\n\r\nREVG\r\n-----END TEST-----\r\n'
	block, rest := decode(input) or {
		assert false, 'decode failed for a body without a header separator'
		return
	}
	assert block.headers == {
		'Proc-Type': ['4,ENCRYPTED']
	}
	assert block.data == decoded_body_bytes
	assert rest == '\r\n'
}

fn test_crlf_indented_folded_header_with_inline_value() {
	input := '-----BEGIN TEST-----\r\nKey-Info: DES-ECB,RSA-MD2,\r\n  9FD3AAD2F2691B9A\r\n\r\nQUJD\r\n-----END TEST-----\r\n'
	block := decode_only(input) or {
		assert false, 'decode_only failed for an indented continuation'
		return
	}
	assert block.headers == {
		'Key-Info': ['DES-ECB,RSA-MD2,9FD3AAD2F2691B9A']
	}
	assert block.data == decoded_body_bytes[..3]
}

fn test_crlf_unindented_continuation_after_a_comma() {
	// as in the RFC 1421 examples, also for the last header before the blank line
	input := '-----BEGIN TEST-----\r\nKey-Info: RSA,\r\nI3rRIGXU\r\nwGrtiUm/\r\nMIC-Info: RSA-MD5,RSA,\r\njV2OfH+n\r\n\r\nQUJD\r\n-----END TEST-----\r\n'
	block := decode_only(input) or {
		assert false, 'decode_only failed for unindented continuations'
		return
	}
	assert block.headers == {
		'Key-Info': ['RSA,I3rRIGXUwGrtiUm/']
		'MIC-Info': ['RSA-MD5,RSA,jV2OfH+n']
	}
	assert block.data == decoded_body_bytes[..3]
}

fn test_lf_headers_with_a_crlf_blank_line() {
	input := '-----BEGIN TEST-----\nKey-Info: \n9FD3AAD2F2691B9A\n\r\nQUJD\n-----END TEST-----\n'
	block := decode_only(input) or {
		assert false, 'decode_only failed for a CRLF blank line after LF headers'
		return
	}
	assert block.headers == {
		'Key-Info': ['9FD3AAD2F2691B9A']
	}
	assert block.data == decoded_body_bytes[..3]
}

fn test_empty_block_keeps_header_like_trailing_input() {
	for ending in ['\n', '\r\n'] {
		trailer := '${ending}trailer: value${ending}${ending}remaining'
		block, rest := decode('-----BEGIN TEST-----${ending}-----END TEST-----' + trailer) or {
			assert false, 'decode failed for an empty block with ${ending.bytes()}'
			return
		}
		assert block == Block.new('TEST')
		assert rest == trailer
	}
}

fn test_empty_block_followed_by_a_block_with_headers() {
	for ending in ['\n', '\r\n'] {
		second := '-----BEGIN TEST-----${ending}Proc-Type: 4,ENCRYPTED${ending}${ending}REVG${ending}-----END TEST-----'
		first, rest := decode('-----BEGIN TEST-----${ending}-----END TEST-----${ending}${second}') or {
			assert false, 'decode failed for an empty first block with ${ending.bytes()}'
			return
		}
		assert first == Block.new('TEST')
		assert rest == ending + second
		block := decode_only(rest) or {
			assert false, 'decode_only failed for the second block with ${ending.bytes()}'
			return
		}
		assert block.headers == {
			'Proc-Type': ['4,ENCRYPTED']
		}
		assert block.data == decoded_body_bytes[3..]
	}
}

// https://github.com/vlang/v/issues/30689
// parse_headers used to stop one line early, so the last header line was dropped.

fn test_single_header_is_parsed() {
	block, rest := decode('-----BEGIN TEST-----\nProc-Type: 4,ENCRYPTED\n\nQUJD\n-----END TEST-----\n') or {
		assert false, 'decode failed'
		return
	}
	assert block.headers == {
		'Proc-Type': ['4,ENCRYPTED']
	}
	assert block.data == 'ABC'.bytes()
	assert rest == '\n'
}

fn test_last_of_several_headers_is_parsed() {
	block := decode_only('-----BEGIN TEST-----\nProc-Type: 4,ENCRYPTED\nDEK-Info: DES-CBC,BFF968AA74691AC1\n\nQUJD\n-----END TEST-----\n') or {
		assert false, 'decode_only failed'
		return
	}
	assert block.headers == {
		'Proc-Type': ['4,ENCRYPTED']
		'DEK-Info':  ['DES-CBC,BFF968AA74691AC1']
	}
	assert block.header_by_key(.dekinfo) == ['DES-CBC,BFF968AA74691AC1']
	assert block.data == 'ABC'.bytes()
}

fn test_last_header_after_a_continuation_line_is_parsed() {
	block := decode_only('-----BEGIN TEST-----\nKey-Info: DES-ECB,RSA-MD2,\n  9FD3AAD2F2691B9A\nDEK-Info: DES-CBC,F8143EDE5960C597\n\nQUJD\n-----END TEST-----\n') or {
		assert false, 'decode_only failed'
		return
	}
	assert block.headers == {
		'Key-Info': ['DES-ECB,RSA-MD2,9FD3AAD2F2691B9A']
		'DEK-Info': ['DES-CBC,F8143EDE5960C597']
	}
	assert block.data == 'ABC'.bytes()
}

fn test_repeated_header_as_last_line_is_kept() {
	block := decode_only('-----BEGIN TEST-----\nRecipient-ID-Symmetric: a,b,1\nRecipient-ID-Symmetric: c,d,2\n\nQUJD\n-----END TEST-----\n') or {
		assert false, 'decode_only failed'
		return
	}
	assert block.headers == {
		'Recipient-ID-Symmetric': ['a,b,1', 'c,d,2']
	}
}

fn test_encoded_headers_round_trip() {
	mut original := Block.new('TEST')
	original.headers['Proc-Type'] = ['4,ENCRYPTED']
	original.headers['DEK-Info'] = ['DES-CBC,BFF968AA74691AC1']
	original.data = 'ABC'.bytes()
	encoded := original.encode() or {
		assert false, 'encode failed'
		return
	}
	decoded := decode_only(encoded) or {
		assert false, 'decode_only failed'
		return
	}
	assert decoded == original
}

// https://github.com/vlang/v/issues/30691
// The type on the END line was never compared with the type on the BEGIN line.

const mismatched_end_lines = [
	'-----BEGIN RSA PRIVATE KEY-----\nQUJD\n-----END CERTIFICATE-----\n',
	'-----BEGIN CERTIFICATE REQUEST-----\nQUJD\n-----END CERTIFICATE-----\n',
	'-----BEGIN CERTIFICATE-----\nQUJD\n-----END CERTIFICATE REQUEST-----\n',
	'-----BEGIN TEST-----\nQUJD\n-----END test-----\n',
	'-----BEGIN TEST-----\nQUJD\n-----END TEST\n',
	'-----BEGIN TEST-----\nQUJD\n-----END -----\n',
	'-----BEGIN TEST-----\n-----END OTHER-----\n',
	'-----BEGIN TEST-----\nProc-Type: 4,ENCRYPTED\n\nQUJD\n-----END OTHER-----\n',
]

fn test_mismatched_end_type_is_rejected() {
	for input in mismatched_end_lines {
		if _, _ := decode(input) {
			assert false, 'decode should return `none` for `${input}`'
		}
		if _ := decode_only(input) {
			assert false, 'decode_only should return `none` for `${input}`'
		}
	}
}

fn test_matching_end_type_is_accepted() {
	block, rest := decode('-----BEGIN RSA PRIVATE KEY-----\nQUJD\n-----END RSA PRIVATE KEY-----\n') or {
		assert false, 'decode failed'
		return
	}
	assert block.block_type == 'RSA PRIVATE KEY'
	assert block.data == 'ABC'.bytes()
	assert rest == '\n'
}

fn test_text_after_matching_end_line_is_returned_as_rest() {
	// as in `pem_test.v`, text after the closing dashes of the END line is
	// handed back to the caller instead of making the block invalid
	block, rest := decode('-----BEGIN TEST-----\nQUJD\n-----END TEST-----Extra stuff\nmore') or {
		assert false, 'decode failed'
		return
	}
	assert block.data == 'ABC'.bytes()
	assert rest == 'Extra stuff\nmore'
}

fn test_consecutive_blocks_of_different_types() {
	input := '-----BEGIN PRIVATE KEY-----\nQUJD\n-----END PRIVATE KEY-----\n-----BEGIN CERTIFICATE-----\nREVG\n-----END CERTIFICATE-----\n'
	first, rest := decode(input) or {
		assert false, 'decode of the first block failed'
		return
	}
	assert first.block_type == 'PRIVATE KEY'
	assert first.data == 'ABC'.bytes()
	second, last := decode(rest) or {
		assert false, 'decode of the second block failed'
		return
	}
	assert second.block_type == 'CERTIFICATE'
	assert second.data == 'DEF'.bytes()
	assert last == '\n'
}

// https://github.com/vlang/v/issues/30693
// Without the blank line after the headers, the headers were lost and their
// text was decoded as part of the base64 body.

fn test_header_without_blank_line() {
	block, rest := decode('-----BEGIN TEST-----\nProc-Type: 4,ENCRYPTED\nQUJD\n-----END TEST-----\n') or {
		assert false, 'decode failed'
		return
	}
	assert block.block_type == 'TEST'
	assert block.headers == {
		'Proc-Type': ['4,ENCRYPTED']
	}
	assert block.data == 'ABC'.bytes()
	assert rest == '\n'
}

fn test_several_headers_without_blank_line() {
	block := decode_only('-----BEGIN TEST-----\nProc-Type: 4,ENCRYPTED\nDEK-Info: DES-CBC,BFF968AA74691AC1\nSGVsbG8s\nIFBFTSE=\n-----END TEST-----\n') or {
		assert false, 'decode_only failed'
		return
	}
	assert block.headers == {
		'Proc-Type': ['4,ENCRYPTED']
		'DEK-Info':  ['DES-CBC,BFF968AA74691AC1']
	}
	assert block.data == 'Hello, PEM!'.bytes()
}

fn test_header_without_blank_line_and_crlf() {
	block := decode_only('-----BEGIN TEST-----\r\nProc-Type: 4,ENCRYPTED\r\nQUJD\r\n-----END TEST-----\r\n') or {
		assert false, 'decode_only failed'
		return
	}
	assert block.headers == {
		'Proc-Type': ['4,ENCRYPTED']
	}
	assert block.data == 'ABC'.bytes()
}

fn test_blank_line_and_no_header_forms_are_unchanged() {
	with_blank := decode_only('-----BEGIN TEST-----\nProc-Type: 4,ENCRYPTED\n\nQUJD\n-----END TEST-----\n') or {
		assert false, 'decode_only failed'
		return
	}
	assert with_blank.headers == {
		'Proc-Type': ['4,ENCRYPTED']
	}
	assert with_blank.data == 'ABC'.bytes()

	no_headers := decode_only('-----BEGIN TEST-----\nQUJD\nQUJD\n-----END TEST-----\n') or {
		assert false, 'decode_only failed'
		return
	}
	assert no_headers.headers.len == 0
	assert no_headers.data == 'ABCABC'.bytes()
}

const colon_error = 'crypto.pem: invalid header character `:`'

fn block_with_headers(headers map[string][]string) pem.Block {
	return pem.Block{
		block_type: 'TEST'
		headers:    headers
		data:       'ABC'.bytes()
	}
}

fn encode_error(block pem.Block) string {
	encoded := block.encode() or { return err.msg() }
	return 'no error, encoded:\n${encoded}'
}

fn test_encode_rejects_a_colon_in_a_header_value() {
	assert encode_error(block_with_headers({
		'Comment': ['a:b']
	})) == colon_error
	assert encode_error(block_with_headers({
		'Comment': [':']
	})) == colon_error
	assert encode_error(block_with_headers({
		'Comment': ['trailing:']
	})) == colon_error
}

fn test_encode_rejects_a_colon_in_any_value_of_a_header() {
	assert encode_error(block_with_headers({
		'Recipient-ID-Symmetric': ['linn@zendia.enet.dec.com,ptf-kmc,3', 'pem-dev:tis.com,ptf-kmc,4']
	})) == colon_error
}

fn test_encode_rejects_a_colon_in_a_later_header() {
	assert encode_error(block_with_headers({
		'Proc-Type': ['4,ENCRYPTED']
		'DEK-Info':  ['DES-CBC:F8143EDE5960C597']
	})) == colon_error
}

fn test_encode_rejects_a_colon_in_the_proc_type_value() {
	assert encode_error(block_with_headers({
		'Proc-Type': ['4,ENCRYPTED:x']
	})) == colon_error
}

fn test_encode_rejects_a_colon_in_a_long_wrapped_value() {
	assert encode_error(block_with_headers({
		'Comment': ['x'.repeat(70) + ':tail']
	})) == colon_error
}

fn test_encode_still_rejects_a_colon_in_a_header_key() {
	assert encode_error(block_with_headers({
		'a:b': ['value']
	})) == colon_error
}

fn test_encode_accepts_header_values_without_a_colon() {
	block := block_with_headers({
		'Proc-Type':              ['4,ENCRYPTED']
		'DEK-Info':               ['DES-CBC,F8143EDE5960C597']
		'Recipient-ID-Symmetric': ['linn@zendia.enet.dec.com,ptf-kmc,3', 'pem-dev@tis.com,ptf-kmc,4']
	})
	encoded := block.encode() or {
		assert false, 'encode failed: ${err}'
		return
	}
	assert encoded == '-----BEGIN TEST-----\n' + 'Proc-Type: 4,ENCRYPTED\n' +
		'DEK-Info: DES-CBC,F8143EDE5960C597\n' +
		'Recipient-ID-Symmetric: linn@zendia.enet.dec.com,ptf-kmc,3\n' +
		'Recipient-ID-Symmetric: pem-dev@tis.com,ptf-kmc,4\n' + '\n' + 'QUJD\n' +
		'-----END TEST-----'
}
