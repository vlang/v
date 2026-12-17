module engine

// How a worker meets the CPU: which one it is pinned to (Options.pin_workers) and
// when it polls instead of sleeping (Spin). Linux uses both (worker_linux.c.v,
// serve_linux.c.v); they are plain code so the tests run everywhere.

const turn_slice = 64 // events between the timer and send checks inside a long turn (VILTRUM_SLICE)
// The adaptive busy-poll window (VILTRUM_SPIN_US). Off by default: it costs ~2.3% more
// instructions per request at one connection, and its latency gain is not measured yet.
const spin_window_ns = i64(0)

// mask_cpus counts the CPUs set in an affinity mask.
fn mask_cpus(mask []u64) int {
	mut n := 0
	for w in mask {
		mut x := w
		for x != 0 {
			x &= x - 1
			n++
		}
	}
	return n
}

// nth_cpu is the number of the i-th CPU (from 0) set in an affinity mask, -1 past the last.
fn nth_cpu(mask []u64, i int) int {
	mut k := i
	for wi, w in mask {
		mut x := w
		for x != 0 {
			if k == 0 {
				mut b := 0
				for x & 1 == 0 {
					x >>= 1
					b++
				}
				return wi * 64 + b
			}
			x &= x - 1
			k--
		}
	}
	return -1
}

// Spin is a worker's adaptive busy-poll. After two waits in a row that returned events
// within window of the turn's end the worker is busy: before it sleeps it polls with a
// zero timeout for up to window, so a burst that is about to arrive does not find it
// in a deep C-state. A wait that sleeps past window ends it, so an idle worker, or one
// at a low rate, never spins. window 0 turns it off.
// shortcut: polls epoll_wait(0); EPIOCSPARAMS (Linux 6.9) busy-polls in the kernel, try it in an A/B later.
struct Spin {
mut:
	window i64 // ns
	quick  int // waits in a row that returned events within window, up to 2
}

// hot tells whether to poll before the next blocking wait.
@[inline]
fn (s &Spin) hot() bool {
	return s.quick >= 2
}

// after records a wait that started at t0, the turn's end, and returned n events at t1.
@[inline]
fn (mut s Spin) after(n int, t0 u64, t1 u64) {
	if n > 0 && i64(t1 - t0) <= s.window {
		if s.quick < 2 {
			s.quick++
		}
	} else {
		s.quick = 0
	}
}
