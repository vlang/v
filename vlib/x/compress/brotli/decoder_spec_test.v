module brotli

import encoding.hex

fn test_decode_dictionary_utf8_uppercase_first() {
	// Reference Brotli decodes this static dictionary transform as "За".
	data := [u8(0x62), 0, 0, 0, 0x04, 0x40, 0x08, 0x12, 0xe6, 0xeb, 0x01]!
	assert decompress(data[..])!.bytestr() == 'За'
}

fn test_decode_dictionary_utf8_uppercase_all() {
	data := [u8(0x62), 0, 0, 0, 0x04, 0x40, 0x08, 0x12, 0xea, 0xeb, 0x0c]!
	assert decompress(data[..])!.bytestr() == 'ЗА'
}

fn test_decode_dictionary_three_byte_uppercase_first() {
	data := [u8(0x62), 0, 0, 0, 0x04, 0x40, 0x08, 0x12, 0xe6, 0x84, 0x01]!
	assert decompress(data[..])!.bytestr() == '“s'
}

fn test_decode_dictionary_three_byte_uppercase_all() {
	data := [u8(0x62), 0, 0, 0, 0x04, 0x40, 0x08, 0x12, 0xea, 0x84, 0x0c]!
	assert decompress(data[..])!.bytestr() == '“S'
}

fn test_decode_dictionary_copy_shortened_below_base_word_length() {
	data := [u8(0x42), 0, 0, 0, 0x04, 0x40, 0x08, 0x12, 0x27, 0x01, 0]!
	assert decompress(data[..])!.bytestr() == 'tim'
}

fn test_decode_dictionary_copy_omitting_entire_word_before_literal() {
	data := [u8(0x02), 0, 0, 0, 0x44, 0x50, 0x09, 0x82, 0x48, 0xb0, 0x08, 0, 0x01]!
	assert decompress(data[..])!.bytestr() == 'A'
}

fn test_reject_dictionary_transform_exceeding_metablock() {
	data := [u8(0x62), 0, 0, 0, 0x04, 0x40, 0x08, 0x12, 0x20, 0x01]!
	if _ := decompress(data[..]) {
		assert false, 'the transformed dictionary word must fit the remaining metablock'
	} else {
		assert err.msg() == 'brotli: transformed dictionary word exceeds metablock'
	}
}

fn test_reject_metadata_alignment_padding() {
	data := [u8(0x8c), 0x03]!
	if _ := decompress(data[..]) {
		assert false, 'metadata alignment padding must be zero'
	} else {
		assert err.msg() == 'brotli: non-zero padding before metadata block'
	}
}

fn test_reject_uncompressed_alignment_padding() {
	data := [u8(0x00), 0, 0x30, 0x41, 0x03]!
	if _ := decompress(data[..]) {
		assert false, 'uncompressed alignment padding must be zero'
	} else {
		assert err.msg() == 'brotli: non-zero padding before uncompressed block'
	}
}

fn test_reject_noncanonical_metadata_length() {
	data := [u8(0x4c), 0, 0, 0x42, 0x03]!
	if _ := decompress(data[..]) {
		assert false, 'metadata length must not have a redundant high byte'
	} else {
		assert err.msg() == 'brotli: non-canonical metadata length'
	}
}

fn test_decode_metadata_with_zero_alignment_padding() {
	assert decompress(hex.decode('0c03')!)! == []u8{}
}

fn test_decode_uncompressed_with_zero_alignment_padding() {
	assert decompress(hex.decode('0000104103')!)!.bytestr() == 'A'
}

fn test_decode_metadata_with_canonical_length() {
	assert decompress(hex.decode('2c004203')!, comment: 'B'.bytes())! == []u8{}
}
