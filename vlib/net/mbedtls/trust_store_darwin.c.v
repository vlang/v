module mbedtls

import encoding.base64
import strings

#flag macos -framework Security
#flag macos -framework CoreFoundation
#insert "@DIR/trust_store_darwin.h"

fn C.v_mbedtls_copy_macos_anchors() voidptr
fn C.v_mbedtls_copy_macos_anchor_data(anchors voidptr, index int) voidptr
fn C.CFArrayGetCount(array voidptr) int
fn C.v_mbedtls_macos_anchor_bytes(data voidptr) &u8
fn C.CFDataGetLength(data voidptr) int
fn C.CFRelease(ref voidptr)

const macos_keychain_path = 'macOS Keychain'

// Skip unsupported anchors, since mbedTLS rejects a bundle with any bad entry.
fn append_macos_anchor(mut pem strings.Builder, der []u8) {
	mut cert := C.mbedtls_x509_crt{}
	C.mbedtls_x509_crt_init(&cert)
	status := C.mbedtls_x509_crt_parse(&cert, der.data, uint(der.len))
	C.mbedtls_x509_crt_free(&cert)
	if status != 0 {
		return
	}
	pem.writeln('-----BEGIN CERTIFICATE-----')
	// Each full 48-byte group encodes to one 64-character PEM line.
	mut line := [64]u8{}
	for start := 0; start < der.len; start += 48 {
		end := if start + 48 < der.len { start + 48 } else { der.len }
		n := base64.encode_in_buffer(der[start..end], &line[0])
		// The encoder wrote exactly n bytes into line.
		unsafe { pem.write_ptr(&line[0], n) }
		pem.write_u8(`\n`)
	}
	pem.writeln('-----END CERTIFICATE-----')
}

// probe_macos_keychain uses the default macOS anchors for this process. An
// empty or unreadable native store cannot be replaced with a broader bundle.
fn probe_macos_keychain() CaStoreProbe {
	anchors := C.v_mbedtls_copy_macos_anchors()
	if anchors == unsafe { nil } {
		return CaStoreProbe{
			state: .unreadable
			path:  macos_keychain_path
		}
	}
	defer { C.CFRelease(anchors) }
	count := C.CFArrayGetCount(anchors)
	mut pem := strings.new_builder(4096)
	mut read_failed := false
	for i in 0 .. count {
		data := C.v_mbedtls_copy_macos_anchor_data(anchors, i)
		if data == unsafe { nil } {
			read_failed = true
			continue
		}
		length := C.CFDataGetLength(data)
		bytes := C.v_mbedtls_macos_anchor_bytes(data)
		if length > 0 && bytes != unsafe { nil } {
			// This view of the CFData is borrowed only until CFRelease below.
			append_macos_anchor(mut pem, unsafe { bytes.vbytes(length) })
		} else {
			read_failed = true
		}
		C.CFRelease(data)
	}
	// The builder has no outstanding views.
	bundle := unsafe { pem.str_and_free() }
	if bundle.len == 0 {
		return CaStoreProbe{
			state: if read_failed { CaStoreState.unreadable } else { CaStoreState.empty }
			path:  macos_keychain_path
		}
	}
	return CaStoreProbe{
		state: .available
		path:  macos_keychain_path
		pem:   bundle
	}
}
