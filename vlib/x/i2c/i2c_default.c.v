module i2c

const unsupported_msg = 'i2c: only Linux /dev/i2c-N devices are supported'

// open is not supported on this platform; only Linux exposes I2C adapters as
// `/dev/i2c-N` character devices.
pub fn open(path string) !&Bus {
	if path == '' {
		return error('i2c: device path must not be empty')
	}
	return error(unsupported_msg)
}

// transfer is not supported on this platform.
pub fn (mut b Bus) transfer(address u8, write []u8, read_len int) ![]u8 {
	validate_address(address)!
	validate_transfer(write, read_len)!
	return error(unsupported_msg)
}

// close is not supported on this platform.
pub fn (mut b Bus) close() ! {
	return error(unsupported_msg)
}
