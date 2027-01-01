module cert_store

// The Windows ROOT trust store is exposed by the CryptoAPI in crypt32.
#flag windows -l crypt32
#include "@DIR/cert_store_wincrypt.h"

// CertContext mirrors the Win32 CERT_CONTEXT prefix needed here: the encoded
// DER certificate and its length. The remaining fields preserve the C layout
// (pointer fields stay 8-byte aligned on 64-bit).
struct CertContext {
	dw_cert_encoding_type u32
	pb_cert_encoded       &u8
	cb_cert_encoded       u32
	p_cert_info           voidptr
	h_cert_store          voidptr
}

fn C.CertOpenSystemStoreW(h_prov voidptr, sz_subsystem_protocol &u16) voidptr
fn C.CertEnumCertificatesInStore(h_cert_store voidptr, p_prev_cert_context voidptr) voidptr
fn C.CertCloseStore(h_cert_store voidptr, dw_flags u32) bool

// windows_system_store reads DER certificates from the Windows ROOT store.
// CertEnumCertificatesInStore frees the context passed as pPrevCertContext on
// the next call, including the final NULL result, so no context outlives the
// loop step. The store handle is closed after enumeration.
fn windows_system_store() !Store {
	subsystem := 'ROOT'.to_wide()
	defer {
		unsafe { free(subsystem) }
	}
	store := C.CertOpenSystemStoreW(unsafe { nil }, subsystem)
	if store == nil {
		return error('cert_store: CertOpenSystemStoreW(ROOT) failed')
	}
	mut result := empty_store()
	mut raw := C.CertEnumCertificatesInStore(store, unsafe { nil })
	for raw != nil {
		ctx := unsafe { &CertContext(raw) }
		// The DER buffer belongs to the context, which the next enumeration
		// call frees, so consume it before advancing the enumeration.
		der := unsafe { ctx.pb_cert_encoded.vbytes(int(ctx.cb_cert_encoded)) }
		if der.len > 0 {
			result.append_der(der) or {}
		}
		raw = C.CertEnumCertificatesInStore(store, ctx)
	}
	C.CertCloseStore(store, u32(0))
	return result
}
