module mbedtls

import encoding.base64

#flag -framework Security
#flag -framework CoreFoundation

#include <Security/Security.h>
#include <CoreFoundation/CoreFoundation.h>

fn C.SecTrustCopyAnchorCertificates(anchors &voidptr) i32
fn C.SecCertificateCopyData(certificate voidptr) voidptr
fn C.CFArrayGetCount(array voidptr) i64
fn C.CFArrayGetValueAtIndex(array voidptr, index i64) voidptr
fn C.CFDataGetBytePtr(data voidptr) &u8
fn C.CFDataGetLength(data voidptr) i64
fn C.CFRelease(ref voidptr)

const macos_keychain_path = 'macOS Keychain'

// pem_from_der wraps a DER certificate into a PEM block with 64-column
// base64 lines, as PEM readers (including Mbed TLS) expect.
fn pem_from_der(der []u8) string {
	encoded := base64.encode(der)
	mut pem := '-----BEGIN CERTIFICATE-----\n'
	for i := 0; i < encoded.len; i += 64 {
		end := if i + 64 < encoded.len { i + 64 } else { encoded.len }
		pem += encoded[i..end] + '\n'
	}
	pem += '-----END CERTIFICATE-----\n'
	return pem
}

// probe_macos_keychain reads the system anchor certificates that macOS
// manages in the Keychain, through the Security framework. The Keychain is
// the authoritative store on macOS, so callers should only fall back to the
// Unix bundle paths when this reports `.absent` (which it does not).
fn probe_macos_keychain() CaStoreProbe {
	mut anchors := unsafe { voidptr(0) }
	status := unsafe { C.SecTrustCopyAnchorCertificates(&anchors) }
	if status != 0 || anchors == unsafe { nil } {
		return CaStoreProbe{
			state: .unreadable
			path:  macos_keychain_path
		}
	}
	count := int(C.CFArrayGetCount(anchors))
	mut pem := ''
	for i in 0 .. count {
		cert := C.CFArrayGetValueAtIndex(anchors, i64(i))
		if cert == unsafe { nil } {
			continue
		}
		data := C.SecCertificateCopyData(cert)
		if data == unsafe { nil } {
			continue
		}
		length := int(C.CFDataGetLength(data))
		bytes := C.CFDataGetBytePtr(data)
		if length > 0 && bytes != unsafe { nil } {
			pem += pem_from_der(unsafe { bytes.vbytes(length) })
		}
		C.CFRelease(data)
	}
	C.CFRelease(anchors)
	if count == 0 {
		return CaStoreProbe{
			state: .empty
			path:  macos_keychain_path
		}
	}
	if pem == '' {
		return CaStoreProbe{
			state: .unreadable
			path:  macos_keychain_path
		}
	}
	return CaStoreProbe{
		state: .available
		path:  macos_keychain_path
		pem:   pem
	}
}
