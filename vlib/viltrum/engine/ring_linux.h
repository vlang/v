// ring_linux.h: a worker's sends batched through io_uring. Sockets are still readied
// by epoll and read with recv; what a turn of the loop wrote goes to the kernel in one
// io_uring_enter instead of one send() a connection. Every send carries MSG_DONTWAIT,
// so it completes inside that call (a full socket answers -EAGAIN at once, which
// viltrum_ring_new checks first): once viltrum_ring_submit returns, the kernel holds
// none of the buffers. Where io_uring is missing (no header, kernel before 5.7),
// refused (seccomp, kernel.io_uring_disabled) or VILTRUM_IO_URING=0 is set,
// viltrum_ring_new returns NULL and the worker calls send().
#ifndef VILTRUM_RING_LINUX_H
#define VILTRUM_RING_LINUX_H

#include <errno.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <sys/socket.h>
#include <sys/syscall.h>
#include <unistd.h>

#if defined(__has_include)
#if __has_include(<linux/io_uring.h>)
#include <linux/io_uring.h>
#endif
#endif

// The rings' head and tail are shared with the kernel: acquire loads, release stores.
// tcc has no __atomic builtins; on x86-64 (a total store order) a compiler barrier
// around a volatile access is the same thing, elsewhere tcc builds go without the ring.
#if defined(__TINYC__)
#if defined(__x86_64__)
#define VILTRUM_RING_ATOMICS 1
static inline unsigned viltrum_ring_load(unsigned *p) {
	unsigned v = *(volatile unsigned *)p;
	__asm__ __volatile__("" ::: "memory");
	return v;
}
static inline void viltrum_ring_store(unsigned *p, unsigned v) {
	__asm__ __volatile__("" ::: "memory");
	*(volatile unsigned *)p = v;
}
#endif
#else
#define VILTRUM_RING_ATOMICS 1
#define viltrum_ring_load(p) __atomic_load_n((p), __ATOMIC_ACQUIRE)
#define viltrum_ring_store(p, v) __atomic_store_n((p), (v), __ATOMIC_RELEASE)
#endif

// One connection's output in a batch: slab[off..off + len] on fd. sent is what the
// kernel took. fd -1: the connection closed before the batch went out.
typedef struct {
	int fd;
	int off;
	int len;
	int sent;
} viltrum_send;

#if defined(IORING_FEAT_FAST_POLL) && defined(VILTRUM_RING_ATOMICS) // 5.7 headers: IORING_OP_SEND, one mapping

#include <sys/mman.h>

#ifndef __NR_io_uring_setup
#define __NR_io_uring_setup 425 // the same number on every architecture but alpha
#endif
#ifndef __NR_io_uring_enter
#define __NR_io_uring_enter 426
#endif

typedef struct {
	int                  fd;
	unsigned             queued; // in the submission queue, not yet given to the kernel
	unsigned            *sq_tail, *sq_mask, *sq_array, *cq_head, *cq_tail, *cq_mask;
	struct io_uring_sqe *sqes;
	struct io_uring_cqe *cqes;
	void                *map;
	size_t               map_len, sqes_len;
} viltrum_ring;

static void viltrum_ring_free(viltrum_ring *r) {
	if (!r) {
		return;
	}
	if (r->sqes) {
		munmap(r->sqes, r->sqes_len);
	}
	if (r->map) {
		munmap(r->map, r->map_len);
	}
	close(r->fd);
	free(r);
}

// viltrum_ring_send queues a send of buf[0..len] on fd; ud comes back with its result.
// The caller queues at most the ring's entries between submits.
static void viltrum_ring_send(viltrum_ring *r, int fd, const void *buf, unsigned len, uint64_t ud) {
	unsigned             tail = *r->sq_tail, i = tail & *r->sq_mask;
	struct io_uring_sqe *s = &r->sqes[i];
	memset(s, 0, sizeof *s);
	s->opcode = IORING_OP_SEND;
	s->fd = fd;
	s->addr = (uint64_t)(uintptr_t)buf;
	s->len = len;
	s->msg_flags = MSG_DONTWAIT | MSG_NOSIGNAL;
	s->user_data = ud;
	r->sq_array[i] = i;
	viltrum_ring_store(r->sq_tail, tail + 1);
	r->queued++;
}

static unsigned viltrum_ring_ready(viltrum_ring *r) {
	return viltrum_ring_load(r->cq_tail) - *r->cq_head;
}

// viltrum_ring_submit gives the kernel the queued sends and returns when all of them
// have completed, which is within the one call. 0, or -errno when the ring failed:
// viltrum_ring_next still reports the sends that completed, the rest never went out.
static int viltrum_ring_submit(viltrum_ring *r) {
	unsigned want = viltrum_ring_ready(r) + r->queued;
	while (r->queued > 0) {
		long n = syscall(__NR_io_uring_enter, r->fd, r->queued, r->queued, IORING_ENTER_GETEVENTS, NULL, 0);
		if (n < 0) {
			if (errno == EINTR) {
				continue;
			}
			return -errno;
		}
		r->queued -= (unsigned)n;
	}
	// not expected: MSG_DONTWAIT sends complete as they are submitted
	while (viltrum_ring_ready(r) < want) {
		long n = syscall(__NR_io_uring_enter, r->fd, 0, want - viltrum_ring_ready(r), IORING_ENTER_GETEVENTS, NULL, 0);
		if (n < 0 && errno != EINTR) {
			return -errno;
		}
	}
	return 0;
}

// viltrum_ring_next takes the next completion: 1 with its ud and result, 0 when none.
static int viltrum_ring_next(viltrum_ring *r, uint64_t *ud, int *res) {
	unsigned head = *r->cq_head;
	if (head == viltrum_ring_load(r->cq_tail)) {
		return 0;
	}
	struct io_uring_cqe *e = &r->cqes[head & *r->cq_mask];
	*ud = e->user_data;
	*res = e->res;
	viltrum_ring_store(r->cq_head, head + 1);
	return 1;
}

// viltrum_ring_probe sends on a full socket through the ring: the send must complete
// in the call with -EAGAIN. A kernel without IORING_OP_SEND fails it (-EINVAL); one
// that would wait for room instead leaves no completion. Either way the ring is not used.
static int viltrum_ring_probe(viltrum_ring *r) {
	static const char junk[4096];
	int               sv[2], small = 4096, ok = 0;
	if (socketpair(AF_UNIX, SOCK_STREAM | SOCK_NONBLOCK | SOCK_CLOEXEC, 0, sv) < 0) {
		return 0;
	}
	setsockopt(sv[0], SOL_SOCKET, SO_SNDBUF, &small, sizeof small);
	while (send(sv[0], junk, sizeof junk, MSG_DONTWAIT | MSG_NOSIGNAL) > 0) {
	}
	viltrum_ring_send(r, sv[0], junk, sizeof junk, 0);
	long n = syscall(__NR_io_uring_enter, r->fd, 1, 0, 0, NULL, 0);
	r->queued = 0;
	if (n == 1 && viltrum_ring_ready(r) == 1) {
		uint64_t ud;
		int      res;
		viltrum_ring_next(r, &ud, &res);
		ok = res == -EAGAIN;
	}
	close(sv[0]);
	close(sv[1]);
	return ok;
}

// viltrum_ring_new sets up a ring for up to entries sends a batch, or returns NULL.
static viltrum_ring *viltrum_ring_new(unsigned entries) {
	const char *off = getenv("VILTRUM_IO_URING");
	if (off && off[0] == '0') {
		return NULL;
	}
	struct io_uring_params p;
	memset(&p, 0, sizeof p);
	int fd = (int)syscall(__NR_io_uring_setup, entries, &p);
	if (fd < 0) {
		return NULL;
	}
	viltrum_ring *r = calloc(1, sizeof *r);
	if (!r) {
		close(fd);
		return NULL;
	}
	r->fd = fd;
	if (!(p.features & IORING_FEAT_SINGLE_MMAP)) {
		viltrum_ring_free(r);
		return NULL;
	}
	size_t sq = p.sq_off.array + p.sq_entries * sizeof(unsigned);
	size_t cq = p.cq_off.cqes + p.cq_entries * sizeof(struct io_uring_cqe);
	r->map_len = sq > cq ? sq : cq;
	char *m = mmap(NULL, r->map_len, PROT_READ | PROT_WRITE, MAP_SHARED | MAP_POPULATE, fd, IORING_OFF_SQ_RING);
	if (m == MAP_FAILED) {
		viltrum_ring_free(r);
		return NULL;
	}
	r->map = m;
	r->sqes_len = p.sq_entries * sizeof(struct io_uring_sqe);
	void *s = mmap(NULL, r->sqes_len, PROT_READ | PROT_WRITE, MAP_SHARED | MAP_POPULATE, fd, IORING_OFF_SQES);
	if (s == MAP_FAILED) {
		viltrum_ring_free(r);
		return NULL;
	}
	r->sqes = s;
	r->sq_tail = (unsigned *)(m + p.sq_off.tail);
	r->sq_mask = (unsigned *)(m + p.sq_off.ring_mask);
	r->sq_array = (unsigned *)(m + p.sq_off.array);
	r->cq_head = (unsigned *)(m + p.cq_off.head);
	r->cq_tail = (unsigned *)(m + p.cq_off.tail);
	r->cq_mask = (unsigned *)(m + p.cq_off.ring_mask);
	r->cqes = (struct io_uring_cqe *)(m + p.cq_off.cqes);
	if (!viltrum_ring_probe(r)) {
		viltrum_ring_free(r);
		return NULL;
	}
	return r;
}

// Fewer sends than this go out with send(): one io_uring_enter costs more than one send
// (one worker, CPU per request: 20.1 us against 18.9 at one connection), and at a low rate
// nearly every turn has a single response. A limit of 8 lost 6% at 8 connections.
#define VILTRUM_RING_MIN 3

// viltrum_ring_batch sends q[0..n], in one call from VILTRUM_RING_MIN on, and sets each
// one's sent; entries with fd -1 are skipped. 0, or -errno when the ring failed: what did
// not go out has sent 0.
static int viltrum_ring_batch(viltrum_ring *r, viltrum_send *q, int n, const char *slab) {
	if (n < VILTRUM_RING_MIN) {
		for (int i = 0; i < n; i++) {
			ssize_t s = q[i].fd < 0 ? 0 : send(q[i].fd, slab + q[i].off, (size_t)q[i].len, MSG_DONTWAIT | MSG_NOSIGNAL);
			q[i].sent = s > 0 ? (int)s : 0;
		}
		return 0;
	}
	int k = 0;
	for (int i = 0; i < n; i++) {
		q[i].sent = 0;
		if (q[i].fd >= 0) {
			viltrum_ring_send(r, q[i].fd, slab + q[i].off, (unsigned)q[i].len, (uint64_t)i);
			k++;
		}
	}
	int      err = k > 0 ? viltrum_ring_submit(r) : 0;
	uint64_t ud;
	int      res;
	while (viltrum_ring_next(r, &ud, &res)) {
		if (res > 0 && ud < (uint64_t)n) {
			q[ud].sent = res;
		}
	}
	return err;
}

#else // no io_uring headers, or tcc off x86-64: the worker always calls send()

typedef struct viltrum_ring viltrum_ring;
static viltrum_ring *viltrum_ring_new(unsigned entries) {
	(void)entries;
	return NULL;
}
static void viltrum_ring_free(viltrum_ring *r) {
	(void)r;
}
static int viltrum_ring_batch(viltrum_ring *r, viltrum_send *q, int n, const char *slab) {
	(void)r, (void)q, (void)n, (void)slab;
	return -ENOSYS;
}

#endif
#endif
