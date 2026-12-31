// vtest build: !windows && !musl?
module pg

import bytes
import os

fn test_copy_input_accepts_reader_and_file_eof() {
	mut buf := []u8{len: 16}
	mut rows := bytes.new_buffer_with_bytes('1\n2\n'.bytes())
	n := copy_read_chunk(mut rows, mut buf)!
	assert buf[..n].bytestr() == '1\n2\n'
	assert copy_read_chunk(mut rows, mut buf)! == 0

	mut file := os.open(os.path_devnull)!
	assert copy_read_chunk(mut file, mut buf)! == 0
	file.close()
	if _ := copy_read_chunk(mut file, mut buf) {
		assert false, 'reading a closed file must still fail'
	}
}
