#ifndef V_NET_MBEDTLS_HELPERS_H
#define V_NET_MBEDTLS_HELPERS_H

#include <string.h>

#if defined(__linux__)
#include <errno.h>
#include <fcntl.h>
#include <sys/socket.h>
#endif

/* Sockets supplied by net.TcpConn bypass mbedTLS's net_prepare(), which ignores
 * SIGPIPE globally. Suppress it on each Linux send instead, retaining the
 * library's error mapping and the application's signal disposition. */
static inline int v_mbedtls_net_send(void *ctx, const unsigned char *buf, size_t len)
{
#if defined(__linux__)
	int fd = ((mbedtls_net_context *)ctx)->fd;
	if (fd < 0) {
		return MBEDTLS_ERR_NET_INVALID_CONTEXT;
	}
	int ret = (int)send(fd, buf, len, MSG_NOSIGNAL);
	if (ret >= 0) {
		return ret;
	}
	int err = errno;
	if (err == EPIPE || err == ECONNRESET) {
		return MBEDTLS_ERR_NET_CONN_RESET;
	}
	if (err == EINTR) {
		return MBEDTLS_ERR_SSL_WANT_WRITE;
	}
	if (err == EAGAIN || err == EWOULDBLOCK) {
		int flags = fcntl(fd, F_GETFL);
		errno = err;
		if ((flags & O_NONBLOCK) == O_NONBLOCK) {
			return MBEDTLS_ERR_SSL_WANT_WRITE;
		}
	}
	return MBEDTLS_ERR_NET_SEND_FAILED;
#else
	return mbedtls_net_send(ctx, buf, len);
#endif
}

static inline void v_mbedtls_ssl_set_bio_nonblocking(mbedtls_ssl_context *ssl, mbedtls_net_context *net)
{
	mbedtls_ssl_set_bio(ssl, net, v_mbedtls_net_send, mbedtls_net_recv, NULL);
}

/* v_mbedtls_ssl_out_left returns the number of encrypted bytes that ssl has not
 * sent yet. A full-duplex caller needs it to notice that a read flushed the
 * record of an unfinished write. */
static inline int v_mbedtls_ssl_out_left(mbedtls_ssl_context *ssl)
{
	return (int)ssl->MBEDTLS_PRIVATE(out_left);
}

/* v_mbedtls_x509_crt_get_pk returns a pointer to crt's embedded public-key
 * context. mbedtls_x509_crt's `pk` field is a plain (non-MBEDTLS_PRIVATE)
 * member, but the struct as a whole is still kept opaque on the V side
 * (too risky to hand-replicate in full, per this module's own convention
 * for mbedtls_x509_crt/mbedtls_pk_context elsewhere) -- this shim is the
 * one place that needs real field access, resolved by the real C compiler
 * against the real struct layout rather than a V-side guess at the offset.
 */
static inline mbedtls_pk_context *v_mbedtls_x509_crt_get_pk(mbedtls_x509_crt *crt)
{
	return &crt->pk;
}

/* These accessors keep mbedtls_x509_crt's MBEDTLS_PRIVATE-wrapped signature
 * fields opaque to V while allowing the standalone QUIC TLS stack to compare
 * a configured certificate chain with ClientHello signature scheme offers.
 */
static inline int v_mbedtls_x509_crt_get_sig_md(mbedtls_x509_crt *crt)
{
	return (int)crt->MBEDTLS_PRIVATE(sig_md);
}

static inline int v_mbedtls_x509_crt_get_sig_pk(mbedtls_x509_crt *crt)
{
	return (int)crt->MBEDTLS_PRIVATE(sig_pk);
}

static inline int v_mbedtls_x509_crt_get_sig_pss_mgf1_md(mbedtls_x509_crt *crt)
{
	if (crt->MBEDTLS_PRIVATE(sig_pk) != MBEDTLS_PK_RSASSA_PSS ||
		crt->MBEDTLS_PRIVATE(sig_opts) == NULL) {
		return -1;
	}
	mbedtls_pk_rsassa_pss_options *opts =
		(mbedtls_pk_rsassa_pss_options *)crt->MBEDTLS_PRIVATE(sig_opts);
	return (int)opts->mgf1_hash_id;
}

static inline int v_mbedtls_x509_crt_get_sig_pss_salt_len(mbedtls_x509_crt *crt)
{
	if (crt->MBEDTLS_PRIVATE(sig_pk) != MBEDTLS_PK_RSASSA_PSS ||
		crt->MBEDTLS_PRIVATE(sig_opts) == NULL) {
		return -1;
	}
	mbedtls_pk_rsassa_pss_options *opts =
		(mbedtls_pk_rsassa_pss_options *)crt->MBEDTLS_PRIVATE(sig_opts);
	return opts->expected_salt_len;
}

static inline int v_mbedtls_x509_crt_get_public_key_type(mbedtls_x509_crt *crt)
{
	return (int)mbedtls_pk_get_type(&crt->pk);
}

static inline mbedtls_x509_crt *v_mbedtls_x509_crt_get_next(mbedtls_x509_crt *crt)
{
	return crt->next;
}

static inline int v_mbedtls_x509_crt_is_self_issued(mbedtls_x509_crt *crt)
{
	return crt->issuer_raw.len == crt->subject_raw.len &&
		memcmp(crt->issuer_raw.p, crt->subject_raw.p, crt->issuer_raw.len) == 0;
}

/* v_mbedtls_pk_ec_group_id returns the EC group ID of an EC public-key
 * context (MBEDTLS_ECP_DP_NONE if pk is not an EC key), so a caller can
 * confirm a certificate's ACTUAL curve matches what a TLS 1.3
 * SignatureScheme name like ecdsa_secp256r1_sha256 specifically claims.
 * mbedtls_pk_verify_ext only checks the key TYPE (EC vs RSA), never the
 * curve, so without this a P-384/P-521 (or any other EC curve) certificate
 * could otherwise be accepted under a scheme name that names one specific
 * curve. mbedtls_pk_ec() takes its mbedtls_pk_context argument BY VALUE
 * (real mbedTLS API, not a V-side assumption) -- resolved here in C, where
 * the struct's size/layout are fully known, rather than attempting a V-side
 * by-value pass of an intentionally-opaque struct type.
 *
 * Returns plain `int` and takes a NON-const pointer, deliberately: this
 * signature has to match the V-side declaration
 * `fn C.v_mbedtls_pk_ec_group_id(pk &C.mbedtls_pk_context) int` EXACTLY.
 * V emits its own prototype for a called C function into every translation
 * unit that needs it, and that TU can also be one that includes this header
 * (the v3 per-module build does exactly this), so a return type or a
 * parameter const-qualifier that differs from the V declaration is a hard
 * "conflicting types" C error, not a warning. V has no way to spell either
 * `const T*` or a C enum return type in an `fn C.` declaration, so the C
 * side is the side that must match.
 */
static inline int v_mbedtls_pk_ec_group_id(mbedtls_pk_context *pk)
{
	const mbedtls_ecp_keypair *kp = mbedtls_pk_ec(*pk);
	if (kp == NULL) {
		return (int)MBEDTLS_ECP_DP_NONE;
	}
	return (int)mbedtls_ecp_keypair_get_group_id(kp);
}

static inline int v_mbedtls_x509_crt_get_public_key_curve_id(mbedtls_x509_crt *crt)
{
	return v_mbedtls_pk_ec_group_id(&crt->pk);
}

/* v_mbedtls_x509_crt_raw_len returns the number of bytes of its DER input
 * that crt's certificate occupies (its raw.len), which excludes any bytes
 * the caller passed after the certificate.
 */
static inline int v_mbedtls_x509_crt_raw_len(mbedtls_x509_crt *crt)
{
	return (int)crt->raw.len;
}

/* v_mbedtls_check_server_cert_usage verifies the leaf certificate's
 * keyUsage (if present) allows digitalSignature and its extendedKeyUsage
 * (if present) allows serverAuth -- the two checks a full TLS handshake's
 * own mbedtls_ssl_check_cert_usage() performs internally that
 * mbedtls_x509_crt_verify() alone does NOT (chain trust + hostname only).
 * Standalone callers that never construct an mbedtls_ssl_context (this
 * module's whole reason to exist) never get that internal check run for
 * them. Returns 0 if both checks pass; both
 * mbedtls_x509_crt_check_key_usage/check_extended_key_usage already treat
 * an ABSENT extension as "allowed" (X.509's own "absent means
 * unrestricted" convention), so this correctly does not over-reject a
 * certificate with no KeyUsage/EKU extensions at all. Non-zero (the first
 * failing check's own mbedTLS error code) if either restricts the
 * certificate's use to something other than a TLS server signing key.
 */
static inline int v_mbedtls_check_server_cert_usage(mbedtls_x509_crt *crt)
{
	int ku_ret = mbedtls_x509_crt_check_key_usage(crt, MBEDTLS_X509_KU_DIGITAL_SIGNATURE);
	if (ku_ret != 0) {
		return ku_ret;
	}
	return mbedtls_x509_crt_check_extended_key_usage(crt, MBEDTLS_OID_SERVER_AUTH,
		MBEDTLS_OID_SIZE(MBEDTLS_OID_SERVER_AUTH));
}

#endif
