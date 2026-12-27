// vtest build: !sanitize-address-gcc && !sanitize-address-clang
import encoding.vorbis
import os

fn test_compilation() {
	assert vorbis.wrapper_version() == '1.22'
}

fn test_decode_file() {
	x := vorbis.decode_file(os.join_path(@VEXEROOT, 'examples/sokol/sounds/pickup.ogg'))!
	assert x.path.ends_with('pickup.ogg')
	assert x.channels == 1
	assert x.sample_rate == 44100
	assert x.sample_len == 5478
}

fn test_decode_bytes() {
	data := os.read_bytes(os.join_path(@VEXEROOT, 'examples/sokol/sounds/pickup.ogg'))!
	mut song := vorbis.decode_bytes(data)!
	defer {
		song.free()
	}
	assert song.path == ':memory:'
	assert song.channels == 1
	assert song.sample_rate == 44100
	assert song.sample_len == 5478
}

fn test_decode_bytes_rejects_invalid_input() {
	if _ := vorbis.decode_bytes([]u8{}) {
		assert false, 'empty input must fail'
	}
	if _ := vorbis.decode_bytes('not an ogg file'.bytes()) {
		assert false, 'invalid input must fail'
	}
}
