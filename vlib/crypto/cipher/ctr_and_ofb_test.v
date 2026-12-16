import crypto.aes
import crypto.cipher
import crypto.des

struct StreamCipher {
	cipher cipher.Stream
}

fn test_ctr_stream_cipher() ! {
	key := '123456789012345678901234'.bytes()
	iv := 'abcdegfh'.bytes()

	block := des.new_cipher(key[..8])
	c := cipher.new_ctr(block, iv)

	_ := StreamCipher{
		cipher: c
	}
}

fn test_ctr_byte_by_byte() {
	key_bytes := [16]u8{init: u8(index)}
	iv_bytes := [16]u8{init: u8(index)}
	input_bytes := [32]u8{init: u8(index)}
	mut output_bytes := [32]u8{}
	// The byte-at-a-time calls use separate fixed input and output buffers.
	key := unsafe { (&key_bytes[0]).vbytes(key_bytes.len) }
	iv := unsafe { (&iv_bytes[0]).vbytes(iv_bytes.len) }
	txt := unsafe { (&input_bytes[0]).vbytes(input_bytes.len) }
	mut out := unsafe { (&output_bytes[0]).vbytes(output_bytes.len) }

	mut ofb := cipher.new_ctr(aes.new_cipher(key) or { panic(err) }, iv)
	for i in 0 .. 32 {
		ofb.xor_key_stream(mut out[i..i + 1], txt[i..i + 1])
	}
	expected_bytes := [u8(10), 149, 9, 182, 69, 107, 246, 66, 249, 202, 158, 83, 202, 94, 228,
		85, 18, 114, 254, 135, 114, 13, 100, 129, 130, 195, 231, 20, 87, 185, 17, 195]!
	// The equality check only reads the expected bytes.
	expected := unsafe { (&expected_bytes[0]).vbytes(expected_bytes.len) }
	assert out == expected
}

fn test_ofb_stream_cipher() ! {
	key := '123456789012345678901234'.bytes()
	iv := 'abcdegfh'.bytes()

	block := des.new_cipher(key[..8])
	c := cipher.new_ofb(block, iv)

	_ := StreamCipher{
		cipher: c
	}
}

fn test_ofb_byte_by_byte() {
	key_bytes := [16]u8{init: u8(index)}
	iv_bytes := [16]u8{init: u8(index)}
	input_bytes := [32]u8{init: u8(index)}
	mut output_bytes := [32]u8{}
	// The byte-at-a-time calls use separate fixed input and output buffers.
	key := unsafe { (&key_bytes[0]).vbytes(key_bytes.len) }
	iv := unsafe { (&iv_bytes[0]).vbytes(iv_bytes.len) }
	txt := unsafe { (&input_bytes[0]).vbytes(input_bytes.len) }
	mut out := unsafe { (&output_bytes[0]).vbytes(output_bytes.len) }

	mut ofb := cipher.new_ofb(aes.new_cipher(key) or { panic(err) }, iv)
	for i in 0 .. 32 {
		ofb.xor_key_stream(mut out[i..i + 1], txt[i..i + 1])
	}
	expected_bytes := [u8(10), 149, 9, 182, 69, 107, 246, 66, 249, 202, 158, 83, 202, 94, 228,
		85, 190, 246, 12, 182, 85, 194, 184, 92, 243, 121, 164, 215, 69, 34, 168, 124]!
	// The equality check only reads the expected bytes.
	expected := unsafe { (&expected_bytes[0]).vbytes(expected_bytes.len) }
	assert out == expected
}
