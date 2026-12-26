#ifndef V_MBEDTLS_MACOS_ANCHORS_H
#define V_MBEDTLS_MACOS_ANCHORS_H

#include <CoreFoundation/CoreFoundation.h>
#include <Security/Security.h>

// Keep the SDK's typed CFArrayRef * out parameter on the C side.
static inline void *v_mbedtls_copy_macos_anchors(void) {
	CFArrayRef anchors = NULL;
	if (SecTrustCopyAnchorCertificates(&anchors) != errSecSuccess) {
		if (anchors) CFRelease(anchors);
		return NULL;
	}
	return (void *)anchors;
}

// The array owns the certificate. The caller owns only the copied data.
static inline void *v_mbedtls_copy_macos_anchor_data(void *anchors, CFIndex i) {
	SecCertificateRef cert = (SecCertificateRef)CFArrayGetValueAtIndex(anchors, i);
	return cert ? (void *)SecCertificateCopyData(cert) : NULL;
}

// V has no const-qualified byte pointer. The returned bytes are read-only.
static inline unsigned char *v_mbedtls_macos_anchor_bytes(void *data) {
	return (unsigned char *)CFDataGetBytePtr(data);
}

#endif
