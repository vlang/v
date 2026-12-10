module spi

#include <errno.h>
#include <fcntl.h>
#include <string.h>
#include <sys/ioctl.h>
#include <unistd.h>
#include <linux/spi/spidev.h>

fn C.open(path &char, flags i32, mode ...int) i32
fn C.close(fd i32) i32
fn C.ioctl(fd i32, request u64, args ...voidptr) i32
fn C.strerror(errnum i32) &char
fn C.SPI_IOC_MESSAGE(n int) u64

// spi_ioc_transfer mirrors `struct spi_ioc_transfer` from <linux/spi/spidev.h>.
struct C.spi_ioc_transfer {
mut:
	tx_buf           u64
	rx_buf           u64
	len              u32
	speed_hz         u32
	delay_usecs      u16
	bits_per_word    u8
	cs_change        u8
	tx_nbits         u8
	rx_nbits         u8
	word_delay_usecs u16
	pad              u8
}

fn open_device(path string, config Config) !&Device {
	fd := C.open(path.str, C.O_RDWR)
	if fd < 0 {
		return error('spi: cannot open ${path}: ${last_error()}')
	}
	mut device := &Device{
		path:   path
		config: config
		fd:     fd
	}
	device.configure() or {
		C.close(fd)
		return err
	}
	return device
}

// configure applies the mode, word size and clock speed to the open device.
fn (mut d Device) configure() ! {
	mode := d.config.mode.value()
	if C.ioctl(d.fd, u64(C.SPI_IOC_WR_MODE), &mode) < 0 {
		return error('spi: cannot set mode on ${d.path}: ${last_error()}')
	}
	bits_per_word := d.config.bits_per_word
	if C.ioctl(d.fd, u64(C.SPI_IOC_WR_BITS_PER_WORD), &bits_per_word) < 0 {
		return error('spi: cannot set bits_per_word on ${d.path}: ${last_error()}')
	}
	max_speed_hz := d.config.max_speed_hz
	if C.ioctl(d.fd, u64(C.SPI_IOC_WR_MAX_SPEED_HZ), &max_speed_hz) < 0 {
		return error('spi: cannot set max_speed_hz on ${d.path}: ${last_error()}')
	}
}

// transfer_buffer runs one full-duplex SPI message. A nil tx or rx buffer means
// that direction is unused, which the kernel fills with zeroes.
fn (mut d Device) transfer_buffer(tx &u8, rx &u8, len int) ! {
	mut message := C.spi_ioc_transfer{}
	message.tx_buf = u64(tx)
	message.rx_buf = u64(rx)
	message.len = u32(len)
	message.speed_hz = d.config.max_speed_hz
	message.bits_per_word = d.config.bits_per_word
	if C.ioctl(d.fd, C.SPI_IOC_MESSAGE(1), &message) < 0 {
		return error('spi: transfer of ${len} bytes failed on ${d.path}: ${last_error()}')
	}
}

// transfer sends `data` and returns the bytes clocked in at the same time.
pub fn (mut d Device) transfer(data []u8) ![]u8 {
	if data.len == 0 {
		return []u8{}
	}
	mut received := []u8{len: data.len}
	d.transfer_buffer(&data[0], unsafe { &received[0] }, data.len)!
	return received
}

// write sends `data` without returning the received bytes.
pub fn (mut d Device) write(data []u8) ! {
	if data.len == 0 {
		return
	}
	d.transfer_buffer(&data[0], unsafe { nil }, data.len)!
}

// read clocks in `len` bytes, sending zeroes.
pub fn (mut d Device) read(len int) ![]u8 {
	if len <= 0 {
		return []u8{}
	}
	mut received := []u8{len: len}
	d.transfer_buffer(unsafe { nil }, unsafe { &received[0] }, len)!
	return received
}

// close closes the device. Closing an already closed device is a no-op.
pub fn (mut d Device) close() ! {
	if d.fd < 0 {
		return
	}
	fd := d.fd
	d.fd = -1
	if C.close(fd) < 0 {
		return error('spi: cannot close ${d.path}: ${last_error()}')
	}
}

// last_error returns the message for the current errno value.
fn last_error() string {
	return unsafe { cstring_to_vstring(C.strerror(C.errno)) }
}
