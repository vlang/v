module spi

const unsupported_error = 'spi: only Linux /dev/spidevN.M devices are supported'

fn open_device(_path string, _config Config) !&Device {
	return error(unsupported_error)
}

// transfer is not supported outside Linux.
pub fn (mut _d Device) transfer(_data []u8) ![]u8 {
	return error(unsupported_error)
}

// write is not supported outside Linux.
pub fn (mut _d Device) write(_data []u8) ! {
	return error(unsupported_error)
}

// read is not supported outside Linux.
pub fn (mut _d Device) read(_len int) ![]u8 {
	return error(unsupported_error)
}

// close is not supported outside Linux.
pub fn (mut _d Device) close() ! {
	return error(unsupported_error)
}
