#ifndef V_CERT_STORE_WINCRYPT_H
#define V_CERT_STORE_WINCRYPT_H

// Minimal Win32 CryptoAPI declarations for reading the system ROOT store.
// Included in place of <wincrypt.h> so generated C does not pull wincrypt.h
// ahead of windows.h/winsock2.h.
#if defined(__i386__)
#define V_CS_WINAPI __stdcall
#else
#define V_CS_WINAPI
#endif

void *V_CS_WINAPI CertOpenSystemStoreW(void *h_prov, const unsigned short *subsystem);
void *V_CS_WINAPI CertEnumCertificatesInStore(void *store, void *prev_cert_context);
int V_CS_WINAPI CertCloseStore(void *store, unsigned int flags);

#endif
