module iconv

// Module iconv provides functions convert between vstring(UTF8) to/from different encodings.

#flag openbsd -I/usr/local/include

#include <iconv.h>

#flag darwin -liconv
#flag freebsd -L/usr/local/lib -liconv
#flag openbsd -L/usr/local/lib -liconv
#flag termux -L/data/data/com.termux/files/usr/lib -liconv

fn C.iconv_open(tocode charptr, fromcode charptr) voidptr
fn C.iconv_close(cd voidptr) i32
fn C.iconv(cd voidptr, inbuf &charptr, inbytesleft &uint, outbuf &charptr, outbytesleft &uint) uint

// codepage_number_to_name returns `CP<n>` for a name made only of digits.
fn codepage_number_to_name(name string) string {
	if name == '' {
		return name
	}
	for c in name {
		if !c.is_digit() {
			return name
		}
	}
	return 'CP' + name
}

// conv convert `fromcode` encoding string to `tocode` encoding string
@[direct_array_access]
fn conv(tocode string, fromcode string, src &u8, src_len int) ![]u8 {
	if src_len < 0 {
		return error('src length error')
	}

	mut src_encoding := fromcode.to_upper()
	mut dst_encoding := tocode.to_upper()

	// As macos-12 has no UTF16LE/UTF16BE/UTF32LE/UTF32BE, change them to UTF-16LE/UTF-16BE/UTF-32LE/UTF-32BE
	match src_encoding {
		'UTF16LE' { src_encoding = 'UTF-16LE' }
		'UTF16BE' { src_encoding = 'UTF-16BE' }
		'UTF32LE' { src_encoding = 'UTF-32LE' }
		'UTF32BE' { src_encoding = 'UTF-32BE' }
		else {}
	}

	match dst_encoding {
		'UTF16LE' { dst_encoding = 'UTF-16LE' }
		'UTF16BE' { dst_encoding = 'UTF-16BE' }
		'UTF32LE' { dst_encoding = 'UTF-32LE' }
		'UTF32BE' { dst_encoding = 'UTF-32BE' }
		else {}
	}

	// A bare number names a code page, as on Windows. glibc iconv has no
	// numeric alias for most code pages (`1252` fails, `CP1252` works).
	src_encoding = codepage_number_to_name(src_encoding)
	dst_encoding = codepage_number_to_name(dst_encoding)

	mut cd := C.iconv_open(charptr(dst_encoding.str), charptr(src_encoding.str))
	if int(cd) == -1 {
		return error("platform can't convert from ${src_encoding} to ${dst_encoding}")
	}
	defer { C.iconv_close(cd) }

	mut dst := []u8{len: (src_len + 1) * 4} // this should be enough to hold the dst encoding string

	mut src_ptr := charptr(src)
	mut dst_ptr := charptr(dst.data)
	mut src_left := uint(src_len)
	mut dst_left := uint(dst.len)
	res := C.iconv(cd, &src_ptr, &src_left, &dst_ptr, &dst_left)
	if res == uint(-1) {
		return error('convert encoding string fail, iconv return ${res}')
	}
	// Stateful target encodings (ISO-2022, UTF-7) only emit the sequence
	// that returns the output to its initial state when iconv is called
	// again with a null input pointer after the input is exhausted.
	// Without this flush the output ends in the last shifted state.
	flush_res := C.iconv(cd, nil, nil, &dst_ptr, &dst_left)
	if flush_res == uint(-1) {
		return error('convert encoding string fail, iconv flush return ${flush_res}')
	}

	// resize dst buf to real length
	dst.trim(dst.len - int(dst_left))
	return dst
}
