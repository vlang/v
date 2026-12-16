import crypto.rand

fn test_linux_amd64_native_random_bytes() ! {
	$if linux && amd64 {
		bytes := rand.bytes(16)!
		assert bytes.len == 16
		mut buffer := []u8{len: 513}
		rand.read(mut buffer)!
		assert buffer[..256] != []u8{len: 256}
		assert buffer[256..512] != []u8{len: 256}
	}
}
