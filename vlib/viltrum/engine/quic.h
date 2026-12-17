// quic.h: QUIC v1 packet protection (RFC 9001 section 5): the Initial secrets from
// the client's first Destination Connection ID, packet keys from a traffic secret,
// AEAD protection on the own AES-128-GCM (aesgcm.h) and header protection with one
// AES block. engine/quic_linux_test.v checks all of it against RFC 9001 Appendix A.
// See docs/design/1.x-http3.md.
#ifndef VILTRUM_QUIC_H
#define VILTRUM_QUIC_H

#include <stddef.h>
#include <stdint.h>
#include <string.h>
#include <arpa/inet.h>
#include <fcntl.h>
#include <linux/filter.h>
#include <netinet/in.h>
#include <netinet/udp.h>
#include <sys/socket.h>
#include <unistd.h>
#include "hs13.h"

// initial_salt for QUIC version 1 (RFC 9001 5.2)
static const uint8_t viltrum_quic_v1_salt[20] = {0x38, 0x76, 0x2c, 0xf7, 0xf5, 0x59, 0x34,
	0xb3, 0x4d, 0x17, 0x9a, 0xe6, 0xa4, 0xc8, 0x0c, 0xad, 0xcc, 0xbb, 0x7f, 0x0a};

// viltrum_quic_initial derives the client's and the server's Initial secrets from
// the Destination Connection ID of the client's first Initial packet.
static int viltrum_quic_initial(const uint8_t *dcid, size_t dcid_len, uint8_t client[32], uint8_t server[32]) {
	uint8_t initial[32];
	int rc = mbedtls_hkdf_extract(viltrum_hs13_md(), viltrum_quic_v1_salt, sizeof viltrum_quic_v1_salt,
		dcid, dcid_len, initial);
	if (rc == 0) {
		rc = viltrum_hs13_expand(initial, "client in", NULL, 0, client, 32);
	}
	if (rc == 0) {
		rc = viltrum_hs13_expand(initial, "server in", NULL, 0, server, 32);
	}
	viltrum_hs13_wipe(initial, sizeof initial);
	return rc;
}

// viltrum_quic_keys derives the packet key, IV and header protection key of a
// traffic secret (RFC 9001 5.1), for AES-128-GCM.
static int viltrum_quic_keys(const uint8_t secret[32], uint8_t key[16], uint8_t iv[12], uint8_t hp[16]) {
	int rc = viltrum_hs13_expand(secret, "quic key", NULL, 0, key, 16);
	if (rc == 0) {
		rc = viltrum_hs13_expand(secret, "quic iv", NULL, 0, iv, 12);
	}
	if (rc == 0) {
		rc = viltrum_hs13_expand(secret, "quic hp", NULL, 0, hp, 16);
	}
	return rc;
}

// viltrum_quic_nonce is the AEAD nonce of packet number pn: the IV with pn XORed
// into its low bytes (RFC 9001 5.3).
static void viltrum_quic_nonce(const uint8_t iv[12], uint64_t pn, uint8_t nonce[12]) {
	memcpy(nonce, iv, 12);
	for (int i = 0; i < 8; i++) {
		nonce[11 - i] ^= (uint8_t)(pn >> (8 * i));
	}
}

#ifdef VILTRUM_GCM_TARGET

// viltrum_quic_mask is the header protection mask of a sample: AES-ECB with the
// header protection key, whose schedule hp holds (RFC 9001 5.4.3).
VILTRUM_GCM_TARGET static void viltrum_quic_mask(const viltrum_gcm *hp, const uint8_t sample[16], uint8_t mask[16]) {
	_mm_storeu_si128((__m128i *)mask, viltrum_aes_block(hp, _mm_loadu_si128((const __m128i *)sample)));
}

#else

static void viltrum_quic_mask(const viltrum_gcm *hp, const uint8_t sample[16], uint8_t mask[16]) {
	(void)hp;
	(void)sample;
	memset(mask, 0, 16);
}

#endif

// viltrum_quic_seal protects a packet in place: pkt holds hdr_len bytes of header,
// whose last pn_len bytes are the packet number pn, then n bytes of frames, and room
// for the 16-byte tag after them. The frames are encrypted, the tag written, then
// the first byte's low bits and the packet number masked. The packet must leave 4
// bytes after the packet number's first byte plus the 16-byte sample: with a short
// packet number the frames are padded until it does (RFC 9001 5.4.2).
static void viltrum_quic_seal(const viltrum_gcm *aead, const viltrum_gcm *hp, const uint8_t iv[12], uint64_t pn,
		uint8_t *pkt, size_t hdr_len, size_t pn_len, size_t n) {
	uint8_t nonce[12];
	viltrum_quic_nonce(iv, pn, nonce);
	viltrum_gcm_seal(aead, nonce, pkt, hdr_len, pkt + hdr_len, pkt + hdr_len, n, pkt + hdr_len + n);
	size_t pn_off = hdr_len - pn_len;
	uint8_t mask[16];
	viltrum_quic_mask(hp, pkt + pn_off + 4, mask);
	pkt[0] ^= mask[0] & ((pkt[0] & 0x80) ? 0x0f : 0x1f);
	for (size_t i = 0; i < pn_len; i++) {
		pkt[pn_off + i] ^= mask[1 + i];
	}
}

// viltrum_quic_decode_pn is the full packet number a truncated one of pn_len bytes
// stands for, the one closest to the next expected (RFC 9000 A.3).
static uint64_t viltrum_quic_decode_pn(uint64_t largest, uint64_t truncated, size_t pn_len) {
	uint64_t expected = largest + 1;
	uint64_t win = (uint64_t)1 << (8 * pn_len);
	uint64_t half = win / 2;
	uint64_t candidate = (expected & ~(win - 1)) | truncated;
	if (candidate + half <= expected && candidate < ((uint64_t)1 << 62) - win) {
		return candidate + win;
	}
	if (candidate > expected + half && candidate >= win) {
		return candidate - win;
	}
	return candidate;
}

// viltrum_quic_open removes the protection of a packet in place. pkt holds len
// bytes, from the first byte to the end of the packet (the Length field's end for a
// long header, the datagram's for a short one), and its packet number starts at
// pn_off. largest is the highest packet number received in this space, or -1 as
// UINT64_MAX when none. On success the header is unmasked, *pn is the full packet
// number, and the frames are pkt[*hdr_len .. *hdr_len + *n]; -1 when the packet is
// too short or does not authenticate (the bytes are then garbage: drop the packet).
static int viltrum_quic_open(const viltrum_gcm *aead, const viltrum_gcm *hp, const uint8_t iv[12], uint64_t largest,
		uint8_t *pkt, size_t len, size_t pn_off, uint64_t *pn, size_t *hdr_len, size_t *n) {
	if (len < pn_off + 4 + 16) {
		return -1;
	}
	uint8_t mask[16];
	viltrum_quic_mask(hp, pkt + pn_off + 4, mask);
	pkt[0] ^= mask[0] & ((pkt[0] & 0x80) ? 0x0f : 0x1f);
	size_t pn_len = (size_t)(pkt[0] & 3) + 1;
	uint64_t t = 0;
	for (size_t i = 0; i < pn_len; i++) {
		pkt[pn_off + i] ^= mask[1 + i];
		t = (t << 8) | pkt[pn_off + i];
	}
	size_t h = pn_off + pn_len;
	if (len < h + 16) {
		return -1;
	}
	uint64_t full = largest == UINT64_MAX ? t : viltrum_quic_decode_pn(largest, t, pn_len);
	uint8_t nonce[12];
	viltrum_quic_nonce(iv, full, nonce);
	size_t body = len - h - 16;
	if (viltrum_gcm_open(aead, nonce, pkt, h, pkt + h, pkt + h, body, pkt + h + body) != 0) {
		return -1;
	}
	*pn = full;
	*hdr_len = h;
	*n = body;
	return 0;
}

// viltrum_quic_flight is hs13's server flight for a ClientHello that came in CRYPTO
// frames: the ServerHello to sh (for Initial packets), EncryptedExtensions with our
// transport parameters tp through Finished to out (for Handshake packets), and the
// secrets to keys.
static int viltrum_quic_flight(const uint8_t *ch, size_t ch_len, const viltrum_hs13_hello *h, const uint8_t *cert,
		size_t cert_len, viltrum_rsa *key, mbedtls_ctr_drbg_context *drbg, const uint8_t *tp, size_t tp_len,
		uint8_t *sh, size_t *sh_len, uint8_t *out, size_t cap, size_t *out_len, viltrum_hs13_keys *keys) {
	uint8_t rnd[96];
	if (mbedtls_ctr_drbg_random(drbg, rnd, sizeof rnd) != 0) {
		return -1;
	}
	int ret = viltrum_hs13_server_flight(rnd, ch, ch_len, h, cert, cert_len, key, NULL, tp, tp_len, sh, sh_len, out,
		cap, out_len, keys);
	viltrum_hs13_wipe(rnd, sizeof rnd);
	return ret;
}

// viltrum_quic_random fills p with n bytes from drbg (connection IDs).
static int viltrum_quic_random(mbedtls_ctr_drbg_context *drbg, uint8_t *p, size_t n) {
	return mbedtls_ctr_drbg_random(drbg, p, n);
}

// The Retry Integrity Tag's fixed key and nonce for QUIC v1 (RFC 9001 5.8).
static const uint8_t viltrum_quic_retry_key[16] = {0xbe, 0x0c, 0x69, 0x0b, 0x9f, 0x66, 0x57, 0x5a, 0x1d,
	0x76, 0x6b, 0x54, 0xe3, 0x68, 0xc8, 0x4e};
static const uint8_t viltrum_quic_retry_nonce[12] = {0x46, 0x15, 0x99, 0xd3, 0x5d, 0x63, 0x2b, 0xf2,
	0x23, 0x98, 0x25, 0xbb};

// viltrum_quic_retry_tag writes the Retry Integrity Tag of the Retry packet pkt (len
// bytes, without the tag) that answers a client whose first Destination Connection ID
// was odcid: AES-128-GCM over nothing, with the pseudo-packet as associated data.
static int viltrum_quic_retry_tag(const uint8_t *odcid, size_t odcid_len, const uint8_t *pkt, size_t len, uint8_t tag[16]) {
	uint8_t aad[1 + 20 + 256];
	if (odcid_len > 20 || len > 256) {
		return -1;
	}
	aad[0] = (uint8_t)odcid_len;
	memcpy(aad + 1, odcid, odcid_len);
	memcpy(aad + 1 + odcid_len, pkt, len);
	viltrum_gcm *g = viltrum_gcm_new();
	if (g == NULL) {
		return -1;
	}
	uint8_t none[16];
	int ret = viltrum_gcm_init(g, viltrum_quic_retry_key, 16);
	if (ret == 0) {
		viltrum_gcm_seal(g, viltrum_quic_retry_nonce, aad, 1 + odcid_len + len, none, none, 0, tag);
	}
	viltrum_gcm_wipe(g);
	free(g);
	return ret;
}

// UDP in batches: recvmmsg and sendmmsg over VILTRUM_UDP_BATCH datagrams at a time.
#define VILTRUM_UDP_BATCH 64

#ifndef UDP_SEGMENT
#define UDP_SEGMENT 103
#endif

typedef struct {
	struct mmsghdr m[VILTRUM_UDP_BATCH];
	struct iovec iov[VILTRUM_UDP_BATCH];
	struct sockaddr_storage addr[VILTRUM_UDP_BATCH];
	uint32_t alen[VILTRUM_UDP_BATCH];
	char ctl[VILTRUM_UDP_BATCH][CMSG_SPACE(sizeof(uint16_t))];
} viltrum_udp_batch;

// viltrum_udp_gso is whether the kernel takes UDP_SEGMENT (Linux 4.18+) on fd.
static int viltrum_udp_gso(int fd) {
	int seg = 1200;
	if (setsockopt(fd, SOL_UDP, UDP_SEGMENT, &seg, sizeof seg) != 0) {
		return 0;
	}
	seg = 0;
	setsockopt(fd, SOL_UDP, UDP_SEGMENT, &seg, sizeof seg);
	return 1;
}

static viltrum_udp_batch *viltrum_udp_batch_new(void) {
	return (viltrum_udp_batch *)calloc(1, sizeof(viltrum_udp_batch));
}

#ifndef SO_ATTACH_REUSEPORT_CBPF
#define SO_ATTACH_REUSEPORT_CBPF 51
#endif

// viltrum_udp_steer gives fd's SO_REUSEPORT group (one socket per worker, bound in
// worker order) a program that picks the socket by the first byte of a datagram's
// Destination Connection ID, modulo n: our connection IDs start with their worker's
// index, so a connection's packets reach the worker that holds it whatever the
// client's address. The program sees the UDP payload. 0, or -1 when the kernel refuses
// it (before Linux 4.5).
static int viltrum_udp_steer(int fd, uint32_t n) {
	struct sock_filter code[] = {
		BPF_STMT(BPF_LD | BPF_B | BPF_ABS, 0),            // the first byte
		BPF_JUMP(BPF_JMP | BPF_JSET | BPF_K, 0x80, 0, 2), // long header?
		BPF_STMT(BPF_LD | BPF_B | BPF_ABS, 6),            // long: past version and DCID length
		BPF_STMT(BPF_JMP | BPF_JA, 1),
		BPF_STMT(BPF_LD | BPF_B | BPF_ABS, 1), // short: right after the first byte
		BPF_STMT(BPF_ALU | BPF_MOD | BPF_K, n),
		BPF_STMT(BPF_RET | BPF_A, 0),
	};
	struct sock_fprog prog = {(unsigned short)(sizeof code / sizeof code[0]), code};
	return setsockopt(fd, SOL_SOCKET, SO_ATTACH_REUSEPORT_CBPF, &prog, sizeof prog);
}

// viltrum_udp_open binds a non-blocking UDP socket with SO_REUSEPORT to host:port
// (an IPv4 or IPv6 literal; empty for any IPv4 address); -1 on failure.
static int viltrum_udp_open(const char *host, int port) {
	struct sockaddr_storage ss;
	memset(&ss, 0, sizeof ss);
	socklen_t len;
	int family;
	struct sockaddr_in *a4 = (struct sockaddr_in *)&ss;
	struct sockaddr_in6 *a6 = (struct sockaddr_in6 *)&ss;
	if (host[0] == 0 || inet_pton(AF_INET, host, &a4->sin_addr) == 1) {
		family = AF_INET;
		a4->sin_family = AF_INET;
		a4->sin_port = htons((uint16_t)port);
		len = sizeof *a4;
	} else if (inet_pton(AF_INET6, host, &a6->sin6_addr) == 1) {
		family = AF_INET6;
		a6->sin6_family = AF_INET6;
		a6->sin6_port = htons((uint16_t)port);
		len = sizeof *a6;
	} else {
		return -1;
	}
	int fd = socket(family, SOCK_DGRAM | SOCK_NONBLOCK | SOCK_CLOEXEC, 0);
	if (fd < 0) {
		return -1;
	}
	int one = 1;
	// the receive buffer is the queue under load: as large as the host allows
	int buf = 8 << 20;
	if (setsockopt(fd, SOL_SOCKET, SO_REUSEPORT, &one, sizeof one) != 0 || bind(fd, (struct sockaddr *)&ss, len) != 0) {
		close(fd);
		return -1;
	}
	if (setsockopt(fd, SOL_SOCKET, SO_RCVBUFFORCE, &buf, sizeof buf) != 0) {
		setsockopt(fd, SOL_SOCKET, SO_RCVBUF, &buf, sizeof buf);
	}
	if (setsockopt(fd, SOL_SOCKET, SO_SNDBUFFORCE, &buf, sizeof buf) != 0) {
		setsockopt(fd, SOL_SOCKET, SO_SNDBUF, &buf, sizeof buf);
	}
	return fd;
}

// viltrum_udp_recv reads up to VILTRUM_UDP_BATCH datagrams into bufs, each bytes apart;
// their lengths and senders are then in b. The count, or -1 (errno) when none.
static int viltrum_udp_recv(int fd, viltrum_udp_batch *b, uint8_t *bufs, size_t each) {
	for (int i = 0; i < VILTRUM_UDP_BATCH; i++) {
		b->iov[i].iov_base = bufs + (size_t)i * each;
		b->iov[i].iov_len = each;
		memset(&b->m[i].msg_hdr, 0, sizeof(struct msghdr));
		b->m[i].msg_hdr.msg_name = &b->addr[i];
		b->m[i].msg_hdr.msg_namelen = sizeof(struct sockaddr_storage);
		b->m[i].msg_hdr.msg_iov = &b->iov[i];
		b->m[i].msg_hdr.msg_iovlen = 1;
	}
	return recvmmsg(fd, b->m, VILTRUM_UDP_BATCH, MSG_DONTWAIT, NULL);
}

static uint32_t viltrum_udp_len(const viltrum_udp_batch *b, int i) {
	return b->m[i].msg_len;
}

static void *viltrum_udp_addr(viltrum_udp_batch *b, int i) {
	return &b->addr[i];
}

static uint32_t viltrum_udp_addrlen(const viltrum_udp_batch *b, int i) {
	return b->m[i].msg_hdr.msg_namelen;
}

// viltrum_udp_set puts datagram i of a send batch: len bytes at p, to addr.
static void viltrum_udp_set(viltrum_udp_batch *b, int i, uint8_t *p, size_t len, const void *addr, uint32_t alen) {
	b->iov[i].iov_base = p;
	b->iov[i].iov_len = len;
	memcpy(&b->addr[i], addr, alen);
	b->alen[i] = alen;
}

// viltrum_udp_send sends the first n datagrams of b. With gso, a run of datagrams to
// one address, all of one size but the last (which may be shorter), goes as a single
// message the kernel cuts with UDP_SEGMENT: one trip through the stack, and on the
// receiving side one buffer, for up to 64 KB. Datagrams the socket refuses (its buffer
// full) are dropped, as the network may: loss recovery sends them again.
static int viltrum_udp_send(int fd, viltrum_udp_batch *b, int n, int gso) {
	int nm = 0;
	for (int i = 0; i < n;) {
		size_t seg = b->iov[i].iov_len, total = seg;
		int j = i + 1;
		while (gso && j < n && j - i < 64 && b->iov[j - 1].iov_len == seg && b->iov[j].iov_len <= seg
			&& total + b->iov[j].iov_len <= 65000 && b->alen[j] == b->alen[i]
			&& memcmp(&b->addr[j], &b->addr[i], b->alen[i]) == 0) {
			total += b->iov[j].iov_len;
			j++;
		}
		struct msghdr *h = &b->m[nm].msg_hdr;
		memset(h, 0, sizeof *h);
		h->msg_name = &b->addr[i];
		h->msg_namelen = b->alen[i];
		h->msg_iov = &b->iov[i];
		h->msg_iovlen = (size_t)(j - i);
		if (j - i > 1) {
			h->msg_control = b->ctl[nm];
			h->msg_controllen = CMSG_SPACE(sizeof(uint16_t));
			struct cmsghdr *cm = CMSG_FIRSTHDR(h);
			cm->cmsg_level = SOL_UDP;
			cm->cmsg_type = UDP_SEGMENT;
			cm->cmsg_len = CMSG_LEN(sizeof(uint16_t));
			uint16_t s16 = (uint16_t)seg;
			memcpy(CMSG_DATA(cm), &s16, sizeof s16);
		}
		nm++;
		i = j;
	}
	int done = 0;
	while (done < nm) {
		int r = sendmmsg(fd, b->m + done, (unsigned)(nm - done), MSG_DONTWAIT);
		if (r <= 0) {
			break;
		}
		done += r;
	}
	return done;
}

#endif
