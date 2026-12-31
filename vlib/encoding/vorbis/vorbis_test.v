// vtest build: !sanitize-address-gcc && !sanitize-address-clang
import encoding.vorbis
import os

fn test_compilation() {
	assert vorbis.wrapper_version() == '1.22'
}

fn test_decode_file() {
	path := os.join_path(@VEXEROOT, 'examples/sokol/sounds/pickup.ogg')
	mut x := vorbis.decode_file(path)!
	assert x.path == path
	assert voidptr(x.path.str) != voidptr(path.str)
	assert x.path.ends_with('pickup.ogg')
	assert x.channels == 1
	assert x.sample_rate == 44100
	assert x.sample_len == 5478
	x.free()
}
