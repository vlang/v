import encoding.base58

struct StringVector {
	input    string
	expected string
}

fn test_encode() {
	for vector in [
		StringVector{'', ''},
		StringVector{'6263', '2PMCRQ'},
		StringVector{'hello world', 'StV1DL6CwTryKyV'},
		StringVector{'\x00\x00hello world', '11StV1DL6CwTryKyV'},
	]! {
		input, expected := vector.input, vector.expected
		output := base58.encode(input)
		println('> input: `${input}` | ${input.hex()} | => output: `${output}`')
		assert output == expected
	}
}

struct IntVector {
	input    int
	expected string
}

fn test_encode_int() {
	for vector in [
		IntVector{0x6263, '8VG'},
		IntVector{0x61, '2g'},
		IntVector{0x626262, 'a3gV'},
		IntVector{0x636363, 'aPEr'},
	]! {
		input, expected := vector.input, vector.expected
		output := base58.encode_int(input)!
		println('> input: 0x${input:x} | => output: `${output}`')
		assert output == expected
	}
}

fn test_decode() {
	for vector in [
		StringVector{'USm3fpXnKG5EUBx2ndxBDMPVciP5hGey2Jh4NDv6gmeo1LkMeiKrLJUUBk6Z', 'The quick brown fox jumps over the lazy dog.'},
		StringVector{'11StV1DL6CwTryKyV', '\x00\x00hello world'},
		StringVector{'2NEpo7TZRRrLZSi2U', 'Hello World!'},
		StringVector{'14cxpo3MBCYYWCgF74SWTdcmxipnGUsPw3', '\x00\x27\xb5\x89\x1b\x01\xda\x2d\xb7\x4c\xde\x16\x89\xa9\x7a\x2a\xcb\xe2\x3d\x5f\xb1\xc0\x20\x5b\xf6'},
		StringVector{'3vQB7B6MrGQZaxCuFg4oh', 'hello world\xbc\x62\xd4\xb8'},
	]! {
		output, expected := vector.input, vector.expected
		input := base58.decode(output)!
		println('> output: `${output}` | decoded input: `${input}` | bytes: ${input.hex()}')
		assert input == expected
	}
}
