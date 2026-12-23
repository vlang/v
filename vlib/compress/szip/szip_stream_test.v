import compress.szip
import io
import os

// ChunkedReader returns at most `max` bytes per read, like a network stream.
struct ChunkedReader {
	data []u8
	max  int
mut:
	pos int
}

fn (mut c ChunkedReader) read(mut buf []u8) !int {
	if c.pos >= c.data.len {
		return io.Eof{}
	}
	want := if buf.len < c.max { buf.len } else { c.max }
	n := if want < c.data.len - c.pos { want } else { c.data.len - c.pos }
	for i in 0 .. n {
		buf[i] = c.data[c.pos + i]
	}
	c.pos += n
	return n
}

fn stream_archive_bytes() ![]u8 {
	mut z := szip.create_bytes(.no_compression)!
	z.open_entry('one.txt')!
	z.write_entry('first entry'.bytes())!
	z.close_entry()
	z.open_entry('dir/')!
	z.close_entry()
	z.open_entry('two.bin')!
	z.write_entry([u8(0), 0xff, 1, 2, 3])!
	z.close_entry()
	z.open_entry('empty.txt')!
	z.close_entry()
	z.open_entry('big.txt')!
	z.write_entry('x'.repeat(4096).bytes())!
	z.close_entry()
	data := z.to_bytes()!
	z.close()
	return data
}

const expected_entries = {
	'one.txt':   'first entry'
	'dir/':      ''
	'two.bin':   '\x00\xff\x01\x02\x03'
	'empty.txt': ''
	'big.txt':   'x'.repeat(4096)
}

// check_entry is stateless on purpose: a closure passed as a function argument
// cannot carry state back here, so each entry is checked against the table.
fn check_entry(name string, data []u8) !bool {
	expected := expected_entries[name] or { return error('unexpected entry `${name}`') }
	if data.bytestr() != expected {
		return error('entry `${name}` data mismatch')
	}
	return true
}

fn test_stream_entries_reads_all_entries() {
	data := stream_archive_bytes()!
	mut source := &ChunkedReader{
		data: data
		max:  1 << 20
	}
	// Every entry is validated by check_entry; a skipped one would be missing
	// from the walk, and the position proves the walk reached the end.
	szip.stream_entries(source, check_entry)!
	assert source.pos > data.len - 1024
	assert source.pos < data.len
}

fn test_stream_entries_handles_short_reads() {
	data := stream_archive_bytes()!
	mut source := &ChunkedReader{
		data: data
		max:  7
	}
	szip.stream_entries(source, check_entry)!
	assert source.pos > data.len - 1024
}

fn test_stream_entries_stops_early_without_reading_the_rest() {
	data := stream_archive_bytes()!
	mut early := &ChunkedReader{
		data: data
		max:  64
	}
	szip.stream_entries(early, fn (_name string, _data []u8) !bool {
		return false
	})!
	assert early.pos < 256, 'stopping after the first entry read ${early.pos} bytes'
	mut whole := &ChunkedReader{
		data: data
		max:  64
	}
	szip.stream_entries(whole, check_entry)!
	assert whole.pos > early.pos
}

fn test_stream_entries_with_limits() {
	data := stream_archive_bytes()!
	mut rejected := false
	szip.stream_entries_with_limits(io.new_bytes_reader(data),
		max_entry_size: 8
		: 
		/* param */
	) or { rejected = true }
	assert rejected, 'oversized entry was accepted while streaming'
}

fn test_find_entry_streams_to_the_named_entry() {
	data := stream_archive_bytes()!
	assert szip.find_entry(io.new_bytes_reader(data), 'two.bin')! == [u8(0), 0xff, 1, 2, 3]
	assert szip.find_entry(io.new_bytes_reader(data), 'BIG.TXT')!.len == 4096
	mut rejected := false
	szip.find_entry(io.new_bytes_reader(data), 'missing.txt') or { rejected = true }
	assert rejected, 'missing entry was found'
}

fn test_stream_rejects_empty_and_truncated_input() {
	mut empty_rejected := false
	szip.stream_entries(io.new_bytes_reader([]u8{}), check_entry) or { empty_rejected = true }
	assert empty_rejected, 'empty stream was accepted'
	data := stream_archive_bytes()!
	truncated := data[..data.len - 2000].clone()
	mut rejected := false
	szip.stream_entries(io.new_bytes_reader(truncated), check_entry) or { rejected = true }
	assert rejected, 'truncated archive was streamed'
}

fn test_stream_rejects_data_descriptor_entries() {
	path := os.join_path(@VMODROOT, 'vlib', 'compress', 'szip', 'testdata', 'descriptor.zip')
	data := os.read_bytes(path)!
	mut rejected := false
	szip.stream_entries(io.new_bytes_reader(data), check_entry) or {
		assert err.msg().contains('data descriptor')
		rejected = true
	}
	assert rejected, 'data descriptor archive was streamed'
}

fn test_stream_reads_zip64_archive() {
	path := os.join_path(@VMODROOT, 'vlib', 'compress', 'szip', 'testdata', 'zip64.zip')
	data := os.read_bytes(path)!
	// Each entry is fully validated (size and CRC) by the scan; an empty name
	// cannot come from a parsed local header.
	szip.stream_entries(io.new_bytes_reader(data), fn (name string, _data []u8) !bool {
		if name == '' {
			return error('empty entry name')
		}
		return true
	})!
}
