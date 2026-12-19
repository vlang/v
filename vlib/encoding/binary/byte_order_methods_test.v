module binary

// The endian structs implement the ByteOrder interface through their methods;
// the existing tests call the free functions those methods wrap.

const byte_order_data = [u8(0x01), 0x02, 0x03, 0x04, 0x05, 0x06, 0x07, 0x08]!

fn test_little_endian_byte_order_methods() {
	order := ByteOrder(little_endian)
	data := unsafe { (&byte_order_data[0]).vbytes(byte_order_data.len) }
	assert order.u16(data) == u16(0x0201)
	assert order.u32(data) == u32(0x04030201)
	assert order.u64(data) == u64(0x0807060504030201)

	mut storage := [8]u8{}
	mut buf := unsafe { (&storage[0]).vbytes(storage.len) }
	order.put_u16(mut buf, 0x1234)
	assert storage[..2] == [u8(0x34), 0x12]!
	order.put_u32(mut buf, 0x12345678)
	assert storage[..4] == [u8(0x78), 0x56, 0x34, 0x12]!
	order.put_u64(mut buf, 0x0123456789abcdef)
	assert storage == [u8(0xef), 0xcd, 0xab, 0x89, 0x67, 0x45, 0x23, 0x01]!
}

fn test_big_endian_byte_order_methods() {
	order := ByteOrder(big_endian)
	data := unsafe { (&byte_order_data[0]).vbytes(byte_order_data.len) }
	assert order.u16(data) == u16(0x0102)
	assert order.u32(data) == u32(0x01020304)
	assert order.u64(data) == u64(0x0102030405060708)

	mut storage := [8]u8{}
	mut buf := unsafe { (&storage[0]).vbytes(storage.len) }
	order.put_u16(mut buf, 0x1234)
	assert storage[..2] == [u8(0x12), 0x34]!
	order.put_u32(mut buf, 0x12345678)
	assert storage[..4] == [u8(0x12), 0x34, 0x56, 0x78]!
	order.put_u64(mut buf, 0x0123456789abcdef)
	assert storage == [u8(0x01), 0x23, 0x45, 0x67, 0x89, 0xab, 0xcd, 0xef]!
}

// size reports -1 as soon as an element type has no fixed size, for both the
// fixed-array and the slice forms.
fn test_size_reports_unsupported_element_types() {
	assert size(['a', 'b']!) == -1
	assert size(['a']) == -1
}
