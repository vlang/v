module i2c

#include <linux/i2c.h>
#include <linux/i2c-dev.h>
#include <sys/ioctl.h>
#include <fcntl.h>
#include <unistd.h>
#include <errno.h>

import os

// V does not read C headers, so the layout of the two kernel structs used by
// I2C_RDWR is declared here. The names match <linux/i2c.h> and <linux/i2c-dev.h>,
// which the generated C includes, so no C definition is emitted for them.
struct C.i2c_msg {
	addr  u16
	flags u16
	len   u16
	buf   &u8
}

struct C.i2c_rdwr_ioctl_data {
	msgs  &C.i2c_msg
	nmsgs u32
}

fn C.ioctl(fd i32, request u64, args ...voidptr) i32

// open opens the I2C adapter at `path` (for example '/dev/i2c-1') for
// combined read/write transfers.
pub fn open(path string) !&Bus {
	if path == '' {
		return error('i2c: device path must not be empty')
	}
	fd := C.open(path.str, C.O_RDWR)
	if fd < 0 {
		return error('i2c: cannot open ${path}: ${os.posix_get_error_msg(int(C.errno))}')
	}
	return &Bus{
		fd: int(fd)
	}
}

// transfer performs one combined I2C transaction: it writes `write` (when
// non-empty), then reads `read_len` bytes from the same `address`.
// I2C_RDWR carries the address in each message, so no I2C_SLAVE ioctl is needed.
pub fn (mut b Bus) transfer(address u8, write []u8, read_len int) ![]u8 {
	validate_address(address)!
	validate_transfer(write, read_len)!
	if b.fd < 0 {
		return error('i2c: bus is not open')
	}
	mut msgs := [2]C.i2c_msg{}
	mut nmsgs := 0
	if write.len > 0 {
		msgs[nmsgs] = C.i2c_msg{
			addr:  u16(address)
			flags: 0
			len:   u16(write.len)
			buf:   unsafe { &write[0] }
		}
		nmsgs++
	}
	mut read_buf := []u8{len: read_len}
	if read_len > 0 {
		msgs[nmsgs] = C.i2c_msg{
			addr:  u16(address)
			flags: u16(C.I2C_M_RD)
			len:   u16(read_len)
			buf:   unsafe { &read_buf[0] }
		}
		nmsgs++
	}
	msgs_ptr := unsafe { &msgs[0] }
	data := C.i2c_rdwr_ioctl_data{
		msgs:  msgs_ptr
		nmsgs: u32(nmsgs)
	}
	completed := C.ioctl(i32(b.fd), C.I2C_RDWR, voidptr(&data))
	if completed < 0 {
		return error('i2c: transfer to 0x${address:02x} failed: ${os.posix_get_error_msg(int(C.errno))}')
	}
	check_transfer_count(int(completed), nmsgs)!
	return read_buf
}

// close releases the I2C adapter file descriptor.
pub fn (mut b Bus) close() ! {
	if b.fd < 0 {
		return error('i2c: bus is already closed')
	}
	fd := b.fd
	b.fd = -1
	if C.close(i32(fd)) < 0 {
		return error('i2c: cannot close bus: ${os.posix_get_error_msg(int(C.errno))}')
	}
}
