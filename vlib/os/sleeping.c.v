module os

#include <time.h>

// C.timespec is declared here for the V checker; the C compiler uses <time.h>.
// time_t and long are pointer-sized: 64-bit on amd64, 32-bit on i386.
pub struct C.timespec {
pub mut:
	tv_sec  int
	tv_nsec int
}

fn C.nanosleep(req &C.timespec, rem &C.timespec) i32

// sleep_ms provides a cross platform way to sleep, without having to `import time` for a time.sleep/1 call.
fn sleep_ms(ms i64) {
	$if freestanding || syscalls {
		// loops on nanosleep internally, remasking with the remainder on EINTR
		fs_sleep_ms(ms)
		return
	}
	$if !freestanding && !syscalls {
		$if windows {
			C.Sleep(u32(ms))
		} $else $if vlibc ? {
			if ms > 0 {
				vlibc_sleep_ns(u64(ms) * 1_000_000)
			}
		} $else {
			mut req := C.timespec{int(ms / 1000), int(1_000_000 * (ms % 1000))}
			rem := C.timespec{}
			for C.nanosleep(&req, &rem) < 0 {
				if C.errno == C.EINTR {
					req = rem
				} else {
					break
				}
			}
		}
	}
}
