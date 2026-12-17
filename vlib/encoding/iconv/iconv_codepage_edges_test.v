// vtest build: !docker-ubuntu-musl // needs libiconv to be installed
import encoding.iconv

fn test_codepage_name_variants() {
	ascii := [u8(97), 98, 99]
	assert iconv.vstring_to_encoding('abc', 'CP1252')! == ascii
	assert iconv.vstring_to_encoding('abc', '1252')! == ascii
	assert iconv.encoding_to_vstring(ascii, 'CP1252')! == 'abc'
	assert iconv.encoding_to_vstring(ascii, '1252')! == 'abc'

	wide := iconv.vstring_to_encoding('abc', 'WCHAR_T')!
	assert iconv.encoding_to_vstring(wide, 'WCHAR_T')! == 'abc'
	$if windows {
		// CP_OEMCP is an alias handled only by the Windows implementation, and
		// WCHAR_T is UTF-16 there (libiconv uses a 4-byte wchar_t elsewhere).
		assert iconv.vstring_to_encoding('abc', 'CP_OEMCP')! == ascii
		assert iconv.encoding_to_vstring(ascii, 'CP_OEMCP')! == 'abc'
		assert wide == [u8(97), 0, 98, 0, 99, 0]
	}
}

fn test_utf32_astral_and_invalid_code_points() {
	emoji_le := [u8(0x00), 0xF6, 0x01, 0x00] // U+1F600 little endian
	assert iconv.encoding_to_vstring(emoji_le, 'UTF-32LE')! == '😀'
	emoji_be := [u8(0x00), 0x01, 0xF6, 0x00]
	assert iconv.encoding_to_vstring(emoji_be, 'UTF-32BE')! == '😀'

	$if windows {
		// U+110000 is above the Unicode range. The Windows implementation
		// validates UTF-32 itself; libiconv elsewhere has its own behaviour.
		invalid := [u8(0x00), 0x00, 0x11, 0x00]
		if _ := iconv.encoding_to_vstring(invalid, 'UTF-32LE') {
			assert false, 'an out of range code point was accepted'
		} else {
			assert err.msg().contains('invalid UTF-32')
		}
	}
}

fn test_local_encoding_uses_the_platform_default() {
	mut with_bom := iconv.create_utf_string_with_bom([u8(1), 2], 'LOCAL')
	assert iconv.remove_utf_string_with_bom(with_bom, 'LOCAL') == [u8(1), 2]
	$if windows {
		// LOCAL is ANSI on Windows, which takes no BOM in these helpers.
		assert with_bom == [u8(1), 2]
	} $else {
		// LOCAL is UTF-8 elsewhere, which takes a BOM.
		assert with_bom == [u8(0xEF), 0xBB, 0xBF, 1, 2]
	}
}
