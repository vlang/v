module i2c

// This is the smallest 7-bit address that is not reserved. 0x00..0x02 are
// reserved for general call, CBUS and other special purposes.
pub const min_7bit_address = u8(0x03)
// This is the largest 7-bit address. 0x78..0x7f select 10-bit addressing.
pub const max_7bit_address = u8(0x77)
// The I2C message length field is 16 bits, so one message carries at most this many bytes.
pub const max_transfer_len = 0xffff

// Bus represents an open I2C adapter, normally a `/dev/i2c-N` device.
pub struct Bus {
mut:
	fd int = -1
}

// validate_address checks that `address` is a usable 7-bit I2C address.
// The reserved ranges 0x00..0x02 and 0x78..0x7f are rejected.
pub fn validate_address(address u8) ! {
	if address < min_7bit_address {
		return error('i2c: address 0x${address:02x} is reserved; use a 7-bit address in 0x03..0x77')
	}
	if address > max_7bit_address {
		return error('i2c: address 0x${address:02x} is not a 7-bit address; use 0x03..0x77 (10-bit addressing is not supported)')
	}
}

// validate_transfer checks the lengths of one combined write/read transfer.
fn validate_transfer(write []u8, read_len int) ! {
	if write.len == 0 && read_len == 0 {
		return error('i2c: transfer needs a write buffer or a non-zero read length')
	}
	if write.len > max_transfer_len {
		return error('i2c: write length ${write.len} exceeds the ${max_transfer_len} byte I2C message limit')
	}
	if read_len < 0 {
		return error('i2c: read length must not be negative')
	}
	if read_len > max_transfer_len {
		return error('i2c: read length ${read_len} exceeds the ${max_transfer_len} byte I2C message limit')
	}
}

// transfer_message_count returns how many `i2c_msg` entries a transfer needs:
// one for the write phase and/or one for the read phase.
fn transfer_message_count(write_len int, read_len int) int {
	mut count := 0
	if write_len > 0 {
		count++
	}
	if read_len > 0 {
		count++
	}
	return count
}

// read_reg reads `len` bytes from register `reg` of the device at `address`
// in one combined write-then-read transaction.
pub fn (mut b Bus) read_reg(address u8, reg u8, len int) ![]u8 {
	if len <= 0 {
		return error('i2c: register read length must be positive')
	}
	return b.transfer(address, [reg], len)
}

// write_reg writes `data` to register `reg` of the device at `address`.
pub fn (mut b Bus) write_reg(address u8, reg u8, data []u8) ! {
	mut payload := []u8{cap: data.len + 1}
	payload << reg
	payload << data
	b.transfer(address, payload, 0)!
}

fn check_transfer_count(completed int, expected int) ! {
	if completed != expected {
		return error('i2c: incomplete transfer: completed ${completed} of ${expected} messages')
	}
}
