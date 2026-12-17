module can

import time

#include <errno.h>
#include <linux/can.h>
#include <linux/can/raw.h>
#include <net/if.h>
#include <sys/ioctl.h>
#include <sys/socket.h>
#include <sys/time.h>
#include <unistd.h>

// C mirrors of the Linux SocketCAN structures. The real definitions (and
// their exact sizes) come from the system headers; these declarations only
// give V the field names it needs to read and write them.

// C.ifreq mirrors struct ifreq from <net/if.h>. ifr_name and ifr_ifindex are
// macros in the header, which the generated C still resolves.
struct C.ifreq {
	ifr_name    [16]u8
	ifr_ifindex int
}

// C.can_frame mirrors struct can_frame from <linux/can.h>.
struct C.can_frame {
	can_id  u32
	can_dlc u8
	__pad   u8
	__res0  u8
	__res1  u8
	data    [8]u8
}

// C.sockaddr_can mirrors the address family and interface index fields of
// struct sockaddr_can from <linux/can.h>.
struct C.sockaddr_can {
	can_family  u16
	can_ifindex int
}

// C.timeval mirrors struct timeval from <sys/time.h> on 64-bit Unix.
struct C.timeval {
	tv_sec  i64
	tv_usec i64
}

fn C.socket(domain i32, typ i32, protocol i32) i32

fn C.ioctl(fd i32, request u64, args ...voidptr) i32

fn C.bind(sockfd i32, addr voidptr, addrlen u32) i32

fn C.setsockopt(__fd i32, __level i32, __optname i32, __optval voidptr, __optlen u32) i32

// ifnamsiz is IFNAMSIZ from <net/if.h>: interface names are at most 15 bytes
// plus the terminating NUL.
const ifnamsiz = 16

// Bus is an open SocketCAN connection.
pub struct Bus {
mut:
	fd int = -1
}

// can_last_error wraps the last libc error with a can-specific context.
fn can_last_error(context string) IError {
	code := C.errno
	msg := unsafe { cstring_to_vstring(C.strerror(code)) }
	return error_with_code('can: ${context}: ${msg}', code)
}

// open connects to the CAN interface `ifname` (for example 'can0' or
// 'vcan0') using a raw SocketCAN socket.
pub fn open(ifname string) !&Bus {
	if ifname.len == 0 || ifname.len >= ifnamsiz {
		return error('can: interface name must be 1 to ${ifnamsiz - 1} characters')
	}
	fd := C.socket(C.AF_CAN, C.SOCK_RAW, C.CAN_RAW)
	if fd < 0 {
		return can_last_error('socket')
	}
	mut ifr := C.ifreq{}
	for i in 0 .. ifname.len {
		ifr.ifr_name[i] = ifname[i]
	}
	if C.ioctl(fd, u64(C.SIOCGIFINDEX), &ifr) < 0 {
		e := can_last_error('interface ${ifname}')
		C.close(fd)
		return e
	}
	mut addr := C.sockaddr_can{
		can_family:  u16(C.AF_CAN)
		can_ifindex: ifr.ifr_ifindex
	}
	if C.bind(fd, voidptr(&addr), u32(sizeof(C.sockaddr_can))) < 0 {
		e := can_last_error('bind ${ifname}')
		C.close(fd)
		return e
	}
	return &Bus{
		fd: fd
	}
}

// send writes one frame to the bus. The frame is validated first.
pub fn (mut b Bus) send(frame CanFrame) ! {
	frame.validate()!
	if b.fd < 0 {
		return error('can: bus is closed')
	}
	mut cf := C.can_frame{}
	cf.can_id = frame.can_id()
	cf.can_dlc = u8(frame.data.len)
	for i, byte in frame.data {
		cf.data[i] = byte
	}
	n := C.write(b.fd, &cf, u32(sizeof(C.can_frame)))
	if n < 0 {
		return can_last_error('write')
	}
	if int(n) != sizeof(C.can_frame) {
		return error('can: short write: ${n} of ${sizeof(C.can_frame)} bytes')
	}
}

// receive reads one frame from the bus. It blocks unless a read timeout was
// set with set_read_timeout.
pub fn (mut b Bus) receive() !CanFrame {
	if b.fd < 0 {
		return error('can: bus is closed')
	}
	mut cf := C.can_frame{}
	n := C.read(b.fd, &cf, u32(sizeof(C.can_frame)))
	if n < 0 {
		code := C.errno
		if code == C.EAGAIN || code == C.EWOULDBLOCK {
			return error_with_code('can: receive timed out', code)
		}
		return can_last_error('read')
	}
	if n != i32(sizeof(C.can_frame)) {
		return error('can: short read: ${n} of ${sizeof(C.can_frame)} bytes')
	}
	dlc := if int(cf.can_dlc) > can_max_data_len { can_max_data_len } else { int(cf.can_dlc) }
	mut data := []u8{len: dlc}
	for i in 0 .. dlc {
		data[i] = cf.data[i]
	}
	return frame_from_can_id(cf.can_id, data)
}

// set_read_timeout sets the kernel timeout used by receive. A zero duration
// disables the timeout. Errors from the kernel are ignored; receive will
// simply keep blocking if the timeout could not be applied.
pub fn (mut b Bus) set_read_timeout(d time.Duration) {
	if b.fd < 0 {
		return
	}
	mut us := d.microseconds()
	if us < 0 {
		us = 0
	}
	tv := C.timeval{
		tv_sec:  i64(us / 1_000_000)
		tv_usec: i64(us % 1_000_000)
	}
	C.setsockopt(b.fd, C.SOL_SOCKET, C.SO_RCVTIMEO, &tv, u32(sizeof(C.timeval)))
}

// close closes the bus. It is an error to close an already closed bus.
pub fn (mut b Bus) close() ! {
	if b.fd < 0 {
		return error('can: bus is already closed')
	}
	fd := b.fd
	b.fd = -1
	if C.close(fd) < 0 {
		return can_last_error('close')
	}
}
