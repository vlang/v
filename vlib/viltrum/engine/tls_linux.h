// tls_linux.h: the C side of the engine's mbedtls integration. Things that are
// awkward from V: static tables mbedtls keeps pointers to, BIO callbacks that map
// errno, struct fields V's mbedtls declarations leave opaque, and stat with ns mtime.
#ifndef VILTRUM_TLS_LINUX_H
#define VILTRUM_TLS_LINUX_H

#include <errno.h>
#include <stdint.h>
#include <string.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <mbedtls/ssl.h>
#include <mbedtls/ssl_ciphersuites.h>
#include <mbedtls/net_sockets.h>
#include <mbedtls/x509_crt.h>
#include <mbedtls/pk.h>
#include <mbedtls/ctr_drbg.h>
#include <mbedtls/error.h>
#include <psa/crypto.h>
#include <mbedtls/hkdf.h>
#include <mbedtls/md.h>

// viltrum_tls_wipe zeroes key material where the compiler may not drop the stores.
static void viltrum_tls_wipe(void *p, size_t n) {
	volatile unsigned char *b = (volatile unsigned char *)p;
	for (size_t i = 0; i < n; i++) {
		b[i] = 0;
	}
}

// AEAD only. mbedtls 3.x has no SSLv3, TLS 1.0 or 1.1 at all; the floor below is 1.2.
static const int viltrum_tls_suites[] = {
	MBEDTLS_TLS1_3_AES_128_GCM_SHA256,
	MBEDTLS_TLS1_3_AES_256_GCM_SHA384,
	MBEDTLS_TLS1_3_CHACHA20_POLY1305_SHA256,
	MBEDTLS_TLS_ECDHE_ECDSA_WITH_AES_128_GCM_SHA256,
	MBEDTLS_TLS_ECDHE_RSA_WITH_AES_128_GCM_SHA256,
	MBEDTLS_TLS_ECDHE_ECDSA_WITH_AES_256_GCM_SHA384,
	MBEDTLS_TLS_ECDHE_RSA_WITH_AES_256_GCM_SHA384,
	MBEDTLS_TLS_ECDHE_ECDSA_WITH_CHACHA20_POLY1305_SHA256,
	MBEDTLS_TLS_ECDHE_RSA_WITH_CHACHA20_POLY1305_SHA256,
	0,
};

static const uint16_t viltrum_tls_groups[] = {
	MBEDTLS_SSL_IANA_TLS_GROUP_X25519,
	MBEDTLS_SSL_IANA_TLS_GROUP_SECP256R1,
	MBEDTLS_SSL_IANA_TLS_GROUP_SECP384R1,
	MBEDTLS_SSL_IANA_TLS_GROUP_NONE,
};

// What ALPN offers: HTTP/1.1, and h2 first on a listener that speaks it (mbedtls
// takes the first of ours the client also offers).
static const char *viltrum_tls_alpn[] = {"http/1.1", NULL};
static const char *viltrum_tls_alpn_h2[] = {"h2", "http/1.1", NULL};

// viltrum_tls_policy is what listeners and the client (viltrum_tls_client_conf) share.
static void viltrum_tls_policy(mbedtls_ssl_config *conf, mbedtls_ctr_drbg_context *drbg) {
	mbedtls_ssl_conf_rng(conf, mbedtls_ctr_drbg_random, drbg);
	mbedtls_ssl_conf_min_tls_version(conf, MBEDTLS_SSL_VERSION_TLS1_2);
	mbedtls_ssl_conf_max_tls_version(conf, MBEDTLS_SSL_VERSION_TLS1_3);
	mbedtls_ssl_conf_ciphersuites(conf, viltrum_tls_suites);
	mbedtls_ssl_conf_groups(conf, viltrum_tls_groups);
	mbedtls_ssl_conf_renegotiation(conf, MBEDTLS_SSL_RENEGOTIATION_DISABLED);
}

// viltrum_tls_client_conf applies the client policy (Ctx.fetch to an https upstream, a
// database over TLS): the server's certificate must chain to ca and name the host the
// session was given (mbedtls_ssl_set_hostname), or the handshake fails. http offers
// http/1.1 in ALPN.
static int viltrum_tls_client_conf(mbedtls_ssl_config *conf, mbedtls_x509_crt *ca,
		mbedtls_ctr_drbg_context *drbg, int http) {
	int ret = mbedtls_ssl_config_defaults(conf, MBEDTLS_SSL_IS_CLIENT,
		MBEDTLS_SSL_TRANSPORT_STREAM, MBEDTLS_SSL_PRESET_DEFAULT);
	if (ret != 0) {
		return ret;
	}
	viltrum_tls_policy(conf, drbg);
	mbedtls_ssl_conf_authmode(conf, MBEDTLS_SSL_VERIFY_REQUIRED);
	mbedtls_ssl_conf_ca_chain(conf, ca, NULL);
#if defined(MBEDTLS_SSL_SESSION_TICKETS)
	mbedtls_ssl_conf_session_tickets(conf, MBEDTLS_SSL_SESSION_TICKETS_DISABLED);
#endif
	return http ? mbedtls_ssl_conf_alpn_protocols(conf, viltrum_tls_alpn) : 0;
}

// viltrum_tls_why writes why a client's handshake failed into buf: what is wrong with the
// server's certificate, else mbedtls' words for ret. It returns a number that tells one
// reason from another.
static int64_t viltrum_tls_why(const mbedtls_ssl_context *ssl, int ret, char *buf, size_t n) {
	uint32_t flags = mbedtls_ssl_get_verify_result(ssl);
	buf[0] = 0;
	if (flags == 0 || flags == (uint32_t)-1) {
		mbedtls_strerror(ret, buf, n);
		return ret;
	}
	mbedtls_x509_crt_verify_info(buf, n, "", flags);
	for (char *p = buf; *p != 0; p++) {
		if (*p == 10) { // a line per problem
			*p = p[1] != 0 ? ' ' : 0;
		}
	}
	return flags;
}

// viltrum_tls_conf applies the server policy to conf. The certificate comes from
// cert_cb on every handshake rather than being bound here, which is what lets a
// replaced file take effect without touching live connections.
static int viltrum_tls_conf(mbedtls_ssl_config *conf, int (*cert_cb)(mbedtls_ssl_context *),
		mbedtls_ctr_drbg_context *drbg, int h2) {
	int ret = mbedtls_ssl_config_defaults(conf, MBEDTLS_SSL_IS_SERVER,
		MBEDTLS_SSL_TRANSPORT_STREAM, MBEDTLS_SSL_PRESET_DEFAULT);
	if (ret != 0) {
		return ret;
	}
	viltrum_tls_policy(conf, drbg);
	mbedtls_ssl_conf_authmode(conf, MBEDTLS_SSL_VERIFY_NONE);
#if defined(MBEDTLS_SSL_SESSION_TICKETS) && defined(MBEDTLS_SSL_PROTO_TLS1_3)
	// no ticket keys are configured; do not promise tickets in TLS 1.3 either
	mbedtls_ssl_conf_new_session_tickets(conf, 0);
#endif
	ret = mbedtls_ssl_conf_alpn_protocols(conf, h2 ? viltrum_tls_alpn_h2 : viltrum_tls_alpn);
	if (ret != 0) {
		return ret;
	}
	mbedtls_ssl_conf_cert_cb(conf, cert_cb);
	return 0;
}

// viltrum_bio is the transport under one TLS session. mbedtls reads a record as a
// 5-byte header and then the body, two recv calls; reading ahead into buf turns that
// into one per batch of records. drained means the last recv came back short, so the
// socket is empty until epoll says otherwise (level-triggered, so it will): no
// EAGAIN syscall to find that out. fd points at the Conn's V int, fd_size bytes wide
// (8, or 4 on a 32-bit target).
// exact turns the read-ahead off: each recv takes no more than mbedtls asks for, so
// whatever the client sends behind its Finished stays in the socket for kTLS.
typedef struct {
	const void *fd;
	int fd_size;
	unsigned char *buf;
	size_t cap;
	size_t off;
	size_t len;
	int drained;
	int exact;
} viltrum_bio;

static int viltrum_bio_fd(const viltrum_bio *b) {
	return b->fd_size == 8 ? (int)*(const int64_t *)b->fd : *(const int *)b->fd;
}

// BIO callbacks. MSG_NOSIGNAL: a peer that has gone must not raise SIGPIPE.
static int viltrum_tls_send(void *ctx, const unsigned char *buf, size_t len) {
	ssize_t n = send(viltrum_bio_fd((viltrum_bio *)ctx), buf, len, MSG_NOSIGNAL);
	if (n < 0) {
		if (errno == EAGAIN || errno == EWOULDBLOCK || errno == EINTR) {
			return MBEDTLS_ERR_SSL_WANT_WRITE;
		}
		return MBEDTLS_ERR_NET_SEND_FAILED;
	}
	return (int)n;
}

static int viltrum_tls_recv(void *ctx, unsigned char *buf, size_t len) {
	viltrum_bio *b = (viltrum_bio *)ctx;
	if (b->off == b->len) {
		if (b->drained) {
			return MBEDTLS_ERR_SSL_WANT_READ;
		}
		if (b->exact) {
			ssize_t n = recv(viltrum_bio_fd(b), buf, len, 0);
			if (n < 0) {
				if (errno == EAGAIN || errno == EWOULDBLOCK || errno == EINTR) {
					b->drained = 1;
					return MBEDTLS_ERR_SSL_WANT_READ;
				}
				return MBEDTLS_ERR_NET_RECV_FAILED;
			}
			b->drained = (size_t)n < len;
			return (int)n;
		}
		ssize_t n = recv(viltrum_bio_fd(b), b->buf, b->cap, 0);
		if (n < 0) {
			if (errno == EAGAIN || errno == EWOULDBLOCK || errno == EINTR) {
				b->drained = 1;
				return MBEDTLS_ERR_SSL_WANT_READ;
			}
			return MBEDTLS_ERR_NET_RECV_FAILED;
		}
		if (n == 0) {
			return 0;
		}
		b->off = 0;
		b->len = (size_t)n;
		b->drained = (size_t)n < b->cap;
	}
	size_t k = b->len - b->off;
	if (k > len) {
		k = len;
	}
	memcpy(buf, b->buf + b->off, k);
	b->off += k;
	return (int)k;
}

// net.mbedtls declares session_reset without its result; this keeps it.
static void viltrum_tls_bio_init(viltrum_bio *b, const void *fd, int fd_size, unsigned char *buf,
		size_t cap) {
	b->fd = fd;
	b->fd_size = fd_size;
	b->buf = buf;
	b->cap = cap;
	b->off = 0;
	b->len = 0;
	b->drained = 0;
	b->exact = 1; // until the handshake is done (viltrum_ktls_install or the fallback)
}

// viltrum_tls_bind_bio puts ssl on b, whatever b has read ahead already: hs13 may have
// read the ClientHello it hands to mbedtls.
static void viltrum_tls_bind_bio(mbedtls_ssl_context *ssl, viltrum_bio *b) {
	mbedtls_ssl_set_bio(ssl, b, viltrum_tls_send, viltrum_tls_recv, NULL);
}

// viltrum_tls_check_pair reports whether key is the private half of crt's leaf key.
static int viltrum_tls_check_pair(mbedtls_x509_crt *crt, mbedtls_pk_context *key,
		mbedtls_ctr_drbg_context *drbg) {
	return mbedtls_pk_check_pair(&crt->pk, key, mbedtls_ctr_drbg_random, drbg);
}

static int viltrum_tls_load_key(mbedtls_pk_context *key, const char *path,
		mbedtls_ctr_drbg_context *drbg) {
	return mbedtls_pk_parse_keyfile(key, path, NULL, mbedtls_ctr_drbg_random, drbg);
}

static int viltrum_tls_seed(mbedtls_ctr_drbg_context *drbg, mbedtls_entropy_context *entropy) {
	static const unsigned char pers[] = "viltrum";
	return mbedtls_ctr_drbg_seed(drbg, mbedtls_entropy_func, entropy, pers, sizeof(pers) - 1);
}

// viltrum_tls_secrets receives the TLS 1.3 application traffic secrets as the
// handshake derives them (mbedtls' key export callback), so the record layer can
// move to tls13.v once the handshake is done.
typedef struct {
	unsigned char client[48];
	unsigned char server[48];
	size_t len;
	int have; // 1: client, 2: server
	int suite; // the cipher suite, once the kernel has the records (viltrum_ktls_install)
} viltrum_tls_secrets;

static void viltrum_tls_export(void *p, mbedtls_ssl_key_export_type type, const unsigned char *secret,
		size_t secret_len, const unsigned char client_random[32], const unsigned char server_random[32],
		mbedtls_tls_prf_types prf) {
	(void)client_random;
	(void)server_random;
	(void)prf;
	viltrum_tls_secrets *s = (viltrum_tls_secrets *)p;
	if (secret_len > sizeof(s->client)) {
		return;
	}
	if (type == MBEDTLS_SSL_KEY_EXPORT_TLS1_3_CLIENT_APPLICATION_TRAFFIC_SECRET) {
		memcpy(s->client, secret, secret_len);
		s->len = secret_len;
		s->have |= 1;
	} else if (type == MBEDTLS_SSL_KEY_EXPORT_TLS1_3_SERVER_APPLICATION_TRAFFIC_SECRET) {
		memcpy(s->server, secret, secret_len);
		s->len = secret_len;
		s->have |= 2;
	}
}

static void viltrum_tls_set_export(mbedtls_ssl_context *ssl, viltrum_tls_secrets *s) {
	viltrum_tls_wipe(s, sizeof(*s));
	mbedtls_ssl_set_export_keys_cb(ssl, viltrum_tls_export, s);
}

static int viltrum_tls_is13(const mbedtls_ssl_context *ssl) {
	return mbedtls_ssl_get_version_number(ssl) == MBEDTLS_SSL_VERSION_TLS1_3;
}

// viltrum_tls_fresh is true until a ClientHello has been processed: the next step is
// the one that runs the key exchange and signs with the certificate's key.
static int viltrum_tls_fresh(const mbedtls_ssl_context *ssl) {
	return ssl->MBEDTLS_PRIVATE(state) <= MBEDTLS_SSL_CLIENT_HELLO;
}

// viltrum_tls13_expand is HKDF-Expand-Label (RFC 8446 7.1) with an empty context:
// out_len bytes of label ("key", "iv", "traffic upd") from secret, over SHA-256 or
// SHA-384 as the cipher suite says.
static int viltrum_tls13_expand(int sha384, const unsigned char *secret, size_t secret_len,
		const char *label, unsigned char *out, size_t out_len) {
	unsigned char info[2 + 1 + 6 + 16 + 1];
	size_t ll = strlen(label);
	if (ll > 16) {
		return -1;
	}
	info[0] = (unsigned char)(out_len >> 8);
	info[1] = (unsigned char)out_len;
	info[2] = (unsigned char)(6 + ll);
	memcpy(info + 3, "tls13 ", 6);
	memcpy(info + 9, label, ll);
	info[9 + ll] = 0; // context: empty
	const mbedtls_md_info_t *md = mbedtls_md_info_from_type(sha384 ? MBEDTLS_MD_SHA384 : MBEDTLS_MD_SHA256);
	if (md == NULL) {
		return -1;
	}
	return mbedtls_hkdf_expand(md, secret, secret_len, info, 10 + ll, out, out_len);
}

// kTLS: once mbedtls' handshake is done, a TLS 1.3 session's records are sealed and
// opened by the kernel, with the key and IV expanded from mbedtls' traffic secrets
// and the sequence numbers mbedtls reached. The socket is then read and written
// with plain recv and send.
#include <linux/tls.h>
#include <netinet/tcp.h>
#ifndef SOL_TLS
#define SOL_TLS 282
#endif
#ifndef TCP_ULP
#define TCP_ULP 31
#endif

#define VILTRUM_TLS13_AES128 0x1301
#define VILTRUM_TLS13_AES256 0x1302
#define VILTRUM_TLS13_CHACHA 0x1303

// viltrum_ktls_dir installs one direction (TLS_TX or TLS_RX) from its traffic secret.
static int viltrum_ktls_dir(int fd, int dir, int suite, const unsigned char *secret, size_t secret_len,
		const unsigned char seq[8]) {
	int sha384 = suite == VILTRUM_TLS13_AES256;
	size_t klen = suite == VILTRUM_TLS13_AES128 ? 16 : 32;
	unsigned char key[32], iv[12];
	int rc = -1;
	if (viltrum_tls13_expand(sha384, secret, secret_len, "key", key, klen) != 0
		|| viltrum_tls13_expand(sha384, secret, secret_len, "iv", iv, 12) != 0) {
		goto out;
	}
	if (suite == VILTRUM_TLS13_AES128) {
		struct tls12_crypto_info_aes_gcm_128 ci;
		memset(&ci, 0, sizeof ci);
		ci.info.version = TLS_1_3_VERSION;
		ci.info.cipher_type = TLS_CIPHER_AES_GCM_128;
		memcpy(ci.salt, iv, 4);
		memcpy(ci.iv, iv + 4, 8);
		memcpy(ci.key, key, 16);
		memcpy(ci.rec_seq, seq, 8);
		rc = setsockopt(fd, SOL_TLS, dir, &ci, sizeof ci);
		viltrum_tls_wipe(&ci, sizeof ci);
	} else if (suite == VILTRUM_TLS13_AES256) {
		struct tls12_crypto_info_aes_gcm_256 ci;
		memset(&ci, 0, sizeof ci);
		ci.info.version = TLS_1_3_VERSION;
		ci.info.cipher_type = TLS_CIPHER_AES_GCM_256;
		memcpy(ci.salt, iv, 4);
		memcpy(ci.iv, iv + 4, 8);
		memcpy(ci.key, key, 32);
		memcpy(ci.rec_seq, seq, 8);
		rc = setsockopt(fd, SOL_TLS, dir, &ci, sizeof ci);
		viltrum_tls_wipe(&ci, sizeof ci);
	}
#ifdef TLS_CIPHER_CHACHA20_POLY1305
	else if (suite == VILTRUM_TLS13_CHACHA) {
		struct tls12_crypto_info_chacha20_poly1305 ci;
		memset(&ci, 0, sizeof ci);
		ci.info.version = TLS_1_3_VERSION;
		ci.info.cipher_type = TLS_CIPHER_CHACHA20_POLY1305;
		memcpy(ci.iv, iv, 12);
		memcpy(ci.key, key, 32);
		memcpy(ci.rec_seq, seq, 8);
		rc = setsockopt(fd, SOL_TLS, dir, &ci, sizeof ci);
		viltrum_tls_wipe(&ci, sizeof ci);
	}
#endif
out:
	viltrum_tls_wipe(key, sizeof key);
	viltrum_tls_wipe(iv, sizeof iv);
	return rc;
}

// viltrum_ktls_ulp attaches the kernel's TLS layer to fd: 0 done; -3 the kernel has no
// tls ULP (ENOENT: not built, or the module cannot be loaded), so no socket will get it;
// -1 this socket was refused for its own state (ENOTCONN: the client left right after
// its Finished), and the next one may well take it.
static int viltrum_ktls_ulp(int fd) {
	if (setsockopt(fd, IPPROTO_TCP, TCP_ULP, "tls", sizeof("tls")) == 0) {
		return 0;
	}
	return errno == ENOENT ? -3 : -1;
}

// viltrum_ktls_keys installs both directions on a socket with the tls ULP: 0 done; -1 the
// kernel refused the first (TX: a kernel before 5.1 has no TLS 1.3, one before 5.11 no
// ChaCha20), and a socket with no keys passes bytes through untouched, so mbedtls carries
// the records; -2 TX went in but RX did not, and the connection cannot go on.
static int viltrum_ktls_keys(int fd, int suite, const viltrum_tls_secrets *s, const unsigned char tx[8],
		const unsigned char rx[8]) {
	if (viltrum_ktls_dir(fd, TLS_TX, suite, s->server, s->len, tx) != 0) {
		return -1;
	}
	if (viltrum_ktls_dir(fd, TLS_RX, suite, s->client, s->len, rx) != 0) {
		return -2;
	}
	return 0;
}

// viltrum_ktls_install gives the session's records to the kernel: 0 done; -1 not this
// session (TLS 1.2, a suite the kernel or its headers lack, a socket the kernel refused),
// the records stay on mbedtls; -3 the kernel has no kTLS, the socket untouched; -2 the
// kernel took one direction's keys but not the other's, so the connection cannot go on.
static int viltrum_ktls_install(int fd, mbedtls_ssl_context *ssl, viltrum_tls_secrets *s) {
	int suite = mbedtls_ssl_get_ciphersuite_id_from_ssl(ssl);
	if (mbedtls_ssl_get_version_number(ssl) != MBEDTLS_SSL_VERSION_TLS1_3 || s->have != 3) {
		return -1;
	}
	if (suite != VILTRUM_TLS13_AES128 && suite != VILTRUM_TLS13_AES256) {
#ifdef TLS_CIPHER_CHACHA20_POLY1305
		if (suite != VILTRUM_TLS13_CHACHA) {
			return -1;
		}
#else
		return -1;
#endif
	}
	int ulp = viltrum_ktls_ulp(fd);
	if (ulp != 0) {
		return ulp;
	}
	// the record numbers mbedtls would use next, each direction's from its own counter
	unsigned char rx[8], tx[8];
	memcpy(rx, ssl->MBEDTLS_PRIVATE(in_ctr), 8);
	memcpy(tx, ssl->MBEDTLS_PRIVATE(cur_out_ctr), 8);
	int keys = viltrum_ktls_keys(fd, suite, s, tx, rx);
	if (keys != 0) {
		return keys;
	}
	s->suite = suite;
#ifdef TLS_RX_EXPECT_NO_PAD
	// clients do not pad: let the kernel decrypt straight into our buffer
	int one = 1;
	setsockopt(fd, SOL_TLS, TLS_RX_EXPECT_NO_PAD, &one, sizeof one);
#endif
	return 0;
}

// viltrum_ktls_recv reads plaintext from a kTLS socket: bytes read, 0 at the peer's
// close, -1 nothing now, -2 an error, -3 the next record is not application data.
static int viltrum_ktls_recv(int fd, unsigned char *buf, size_t n) {
	ssize_t r = recv(fd, buf, n, 0);
	if (r >= 0) {
		return (int)r;
	}
	if (errno == EAGAIN || errno == EWOULDBLOCK || errno == EINTR) {
		return -1;
	}
	return errno == EIO ? -3 : -2;
}

// viltrum_ktls_control reads the record a recv stopped at because it is not application
// data, and its type into *type: bytes read, 0 at the peer's close, -1 nothing now, -2
// an error.
static int viltrum_ktls_control(int fd, unsigned char *buf, size_t n, int *type) {
	char cbuf[CMSG_SPACE(sizeof(unsigned char))];
	struct iovec iov = {buf, n};
	struct msghdr msg;
	memset(&msg, 0, sizeof msg);
	msg.msg_iov = &iov;
	msg.msg_iovlen = 1;
	msg.msg_control = cbuf;
	msg.msg_controllen = sizeof cbuf;
	ssize_t r = recvmsg(fd, &msg, MSG_DONTWAIT);
	if (r < 0) {
		return errno == EAGAIN || errno == EWOULDBLOCK || errno == EINTR ? -1 : -2;
	}
	*type = 23;
	struct cmsghdr *cm = CMSG_FIRSTHDR(&msg);
	if (cm != NULL && cm->cmsg_level == SOL_TLS && cm->cmsg_type == TLS_GET_RECORD_TYPE) {
		*type = *CMSG_DATA(cm);
	}
	return (int)r;
}

// viltrum_ktls_rekey moves one direction (TLS_TX or TLS_RX) of a kTLS session to its next
// traffic secret (RFC 8446 7.2), with record numbers from 0: 0 done, -1 not (a kernel
// before 6.14 takes no second key).
static int viltrum_ktls_rekey(int fd, viltrum_tls_secrets *s, int dir) {
	unsigned char *secret = dir == TLS_TX ? s->server : s->client;
	unsigned char next[48];
	static const unsigned char zero[8] = {0};
	int rc = -1;
	if (viltrum_tls13_expand(s->suite == VILTRUM_TLS13_AES256, secret, s->len, "traffic upd", next, s->len) == 0) {
		memcpy(secret, next, s->len);
		rc = viltrum_ktls_dir(fd, dir, s->suite, secret, s->len, zero) == 0 ? 0 : -1;
	}
	viltrum_tls_wipe(next, sizeof next);
	return rc;
}

// viltrum_ktls_record sends one record of type (21 alert, 22 handshake) with body on a
// kTLS socket: 0 sent, -1 the socket is full, -2 an error (one non-blocking attempt).
static int viltrum_ktls_record(int fd, unsigned char type, const unsigned char *body, size_t n) {
	char cbuf[CMSG_SPACE(sizeof(unsigned char))];
	memset(cbuf, 0, sizeof cbuf);
	struct iovec iov = {(void *)body, n};
	struct msghdr msg;
	memset(&msg, 0, sizeof msg);
	msg.msg_iov = &iov;
	msg.msg_iovlen = 1;
	msg.msg_control = cbuf;
	msg.msg_controllen = sizeof cbuf;
	struct cmsghdr *cm = CMSG_FIRSTHDR(&msg);
	cm->cmsg_level = SOL_TLS;
	cm->cmsg_type = TLS_SET_RECORD_TYPE;
	cm->cmsg_len = CMSG_LEN(sizeof(unsigned char));
	*CMSG_DATA(cm) = type;
	ssize_t r = sendmsg(fd, &msg, MSG_NOSIGNAL | MSG_DONTWAIT);
	if (r == (ssize_t)n) {
		return 0;
	}
	return r < 0 && (errno == EAGAIN || errno == EWOULDBLOCK || errno == EINTR) ? -1 : -2;
}

// viltrum_ktls_key_update sends our KeyUpdate (update_not_requested), under the keys it
// retires: 0 sent, -1 the socket is full, -2 an error.
static int viltrum_ktls_key_update(int fd) {
	static const unsigned char msg[5] = {24, 0, 0, 1, 0};
	return viltrum_ktls_record(fd, 22, msg, 5);
}

// viltrum_ktls_close_notify sends the close_notify alert (warning, 0).
static void viltrum_ktls_close_notify(int fd) {
	static const unsigned char alert[2] = {1, 0};
	viltrum_ktls_record(fd, 21, alert, 2);
}

// viltrum_ktls_fits reports whether one packet on fd holds a whole 16 KiB record and its
// overhead (loopback at its default MTU), which is when viltrum_ktls_send should batch.
static int viltrum_ktls_fits(int fd) {
	int mss = 0;
	socklen_t len = sizeof(mss);
	return getsockopt(fd, IPPROTO_TCP, TCP_MAXSEG, &mss, &len) == 0 && mss >= 16384 + 22;
}

// viltrum_ktls_send writes plaintext; the kernel makes the records: bytes taken, -1
// when the socket is full, -2 an error. The kernel pushes each full record to TCP on
// its own. Where a packet has room for more than one (batch: viltrum_ktls_fits), the full
// records go with MSG_MORE and the last one without, so they share packets: four times
// fewer on a large write. MSG_MORE holds back only what does not fill a packet, so at an
// Ethernet MTU it joins no records and the second send is pure cost: one send there. A
// write cut short by a full socket is taken up again from where it stopped, and its last
// send still closes the record.
static int viltrum_ktls_send(int fd, const unsigned char *buf, size_t n, int batch) {
	size_t head = batch && n > 16384 ? (n - 1) / 16384 * 16384 : 0;
	size_t done = 0;
	if (head > 0) {
		ssize_t r = send(fd, buf, head, MSG_NOSIGNAL | MSG_MORE);
		if (r < 0) {
			return (errno == EAGAIN || errno == EWOULDBLOCK || errno == EINTR) ? -1 : -2;
		}
		if ((size_t)r < head) {
			return (int)r;
		}
		done = head;
	}
	ssize_t r = send(fd, buf + done, n - done, MSG_NOSIGNAL);
	if (r >= 0) {
		return (int)(done + r);
	}
	if (done > 0) {
		return (int)done;
	}
	return (errno == EAGAIN || errno == EWOULDBLOCK || errno == EINTR) ? -1 : -2;
}

// FileId tells a replaced file from the one already loaded: a rename onto the path
// changes the inode, an in-place rewrite changes mtime or size.
typedef struct {
	uint64_t dev;
	uint64_t ino;
	int64_t size;
	int64_t mtime_sec;
	int64_t mtime_nsec;
} viltrum_file_id;

static int viltrum_tls_file_id(const char *path, viltrum_file_id *out) {
	struct stat st;
	if (stat(path, &st) != 0) {
		return -1;
	}
	out->dev = (uint64_t)st.st_dev;
	out->ino = (uint64_t)st.st_ino;
	out->size = (int64_t)st.st_size;
	out->mtime_sec = (int64_t)st.st_mtim.tv_sec;
	out->mtime_nsec = (int64_t)st.st_mtim.tv_nsec;
	return 0;
}

#endif
