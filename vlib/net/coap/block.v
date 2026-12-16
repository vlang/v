module coap

// Block is the value of a Block1 or Block2 option (RFC 7959): the block
// number, the more flag marking that further blocks follow, and the size
// exponent. The block size is `16 << szx`, from 16 to 1024 bytes.
pub struct Block {
pub mut:
	num  u32
	more bool
	szx  u8
}

// block_szx returns the size exponent for a block size between 16 and 1024
// bytes, rounding down to the largest supported size.
pub fn block_szx(size int) u8 {
	mut szx := u8(0)
	mut current := 16
	for current * 2 <= size && szx < 6 {
		current *= 2
		szx++
	}
	return szx
}

// encode packs the block into its option value: `NUM << 4 | M << 3 | SZX`.
// NUM is the 20-bit block number field of RFC 7959.
pub fn (b Block) encode() u32 {
	return (b.num & 0xfffff) << 4 | u32(b.more) << 3 | u32(b.szx & 0x07)
}

// decode unpacks a Block option value.
pub fn (b Block) decode(v u32) Block {
	return Block{
		num:  v >> 4
		more: (v >> 3) & 0x01 == 1
		szx:  u8(v & 0x07)
	}
}

// size returns the block size in bytes, `16 << szx`.
pub fn (b Block) size() int {
	return 16 << (b.szx & 0x07)
}

// is_valid reports whether the number and size exponent fit a UDP block option.
pub fn (b Block) is_valid() bool {
	return b.num <= 0xfffff && b.szx <= 6
}

// option encodes the block as a CoAP option with the given number
// (`opt_block1` or `opt_block2`).
pub fn (b Block) option(number u16) Option {
	return uint_option(number, b.encode())
}

// block returns the Block1 or Block2 option of a message, if present.
pub fn (m Message) block(number u16) ?Block {
	opt := m.option(number) or { return none }
	if opt.value.len > 3 {
		return Block{ szx: 7 }
	}
	return Block{}.decode(option_uint(opt))
}
