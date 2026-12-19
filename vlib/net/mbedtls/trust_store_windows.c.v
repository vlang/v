module mbedtls

import encoding.base64

// The Windows CA store is exposed by the CryptoAPI in crypt32.
#flag windows -l crypt32
#include <wincrypt.h>

// CERT_CONTEXT is the subset of the Win32 certificate context needed here: the
// encoded DER certificate and its length. The remaining fields are declared to
// keep the C layout (pointer fields must stay 8-byte aligned on 64-bit).
@[typedef]
struct C.CERT_CONTEXT {
	dwCertEncodingType u32
	pbCertEncoded      &u8
	cbCertEncoded      u32
	pCertInfo          voidptr
	hCertStore         voidptr
}

fn C.CertOpenSystemStoreW(h_prov u64, sz_subsystem_protocol &u16) voidptr
fn C.CertEnumCertificatesInStore(h_cert_store voidptr, p_prev_cert_context voidptr) voidptr
fn C.CertCloseStore(h_cert_store voidptr, dw_flags u32) bool

// windows_root_store_path names the native store in probe results and errors.
const windows_root_store_path = 'windows:ROOT'

// der_to_pem wraps one DER certificate in PEM armor with 64-character lines.
fn der_to_pem(der []u8) string {
	encoded := base64.encode(der)
	mut pem := '-----BEGIN CERTIFICATE-----\n'
	for start := 0; start < encoded.len; start += 64 {
		end := if start + 64 < encoded.len { start + 64 } else { encoded.len }
		pem += encoded[start..end] + '\n'
	}
	return pem + '-----END CERTIFICATE-----\n'
}

// mbedtls_accepts_der reports whether mbedTLS can parse one DER certificate.
// The temporary chain is freed immediately; only the parse result is kept.
fn mbedtls_accepts_der(der []u8) bool {
	chain := build_certificate_chain([der]) or { return false }
	free_certificate_chain(chain)
	return true
}

// probe_native_ca_store reads the usable certificates of the Windows ROOT
// store. A certificate mbedTLS cannot parse is omitted: one stale or
// unsupported OS entry must not make the whole store unusable, because
// SSLConn.init treats any nonzero mbedtls_x509_crt_parse result on the
// selected bundle as fatal. When the store exists but yields no usable
// certificate, the result is `.empty`, never `.available` with an empty PEM.
// Context ownership is handled by the enumeration itself:
// CertEnumCertificatesInStore frees the context passed as pPrevCertContext,
// including the last one when the following call returns NULL, so no context
// outlives the loop. The store handle is closed afterwards.
fn probe_native_ca_store() CaStoreProbe {
	subsystem := 'ROOT'.to_wide()
	defer {
		unsafe { free(subsystem) }
	}
	store := C.CertOpenSystemStoreW(u64(0), subsystem)
	if store == nil {
		return CaStoreProbe{
			state: .unreadable
			path:  windows_root_store_path
		}
	}
	mut pem := ''
	mut count := 0
	mut raw := C.CertEnumCertificatesInStore(store, unsafe { nil })
	for raw != nil {
		ctx := unsafe { &C.CERT_CONTEXT(raw) }
		// The DER buffer belongs to the context, which the next enumeration
		// call frees, so consume it before advancing the enumeration.
		der := unsafe { ctx.pbCertEncoded.vbytes(int(ctx.cbCertEncoded)) }
		if mbedtls_accepts_der(der) {
			pem += der_to_pem(der)
			count++
		}
		raw = C.CertEnumCertificatesInStore(store, ctx)
	}
	C.CertCloseStore(store, u32(0))
	if count == 0 {
		return CaStoreProbe{
			state: .empty
			path:  windows_root_store_path
		}
	}
	return CaStoreProbe{
		state: .available
		path:  windows_root_store_path
		pem:   pem
	}
}
