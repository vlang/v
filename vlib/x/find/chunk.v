module find

import io
import strings

// ChunkWriter accumulates complete records and flushes them to an `io.Writer`
// in bounded chunks, never splitting a record across writes. It lets streaming
// search consumers emit results while a traversal is still running, without
// buffering the full result set.
pub struct ChunkWriter {
mut:
	w           io.Writer
	max_bytes   int
	pending     strings.Builder
	pending_len int
}

// new_chunk_writer returns a ChunkWriter that writes to `w` in chunks of at
// most `max_bytes` bytes. `max_bytes` must be positive.
pub fn new_chunk_writer(mut w io.Writer, max_bytes int) ChunkWriter {
	return ChunkWriter{
		w:         w
		max_bytes: max_bytes
	}
}

// write_record appends `record` to the current chunk, flushing the pending
// complete records first if adding it would exceed `max_bytes`. A record longer
// than `max_bytes` (or a non-positive limit) returns an error rather than
// emitting a split record.
pub fn (mut c ChunkWriter) write_record(record string) ! {
	if c.max_bytes <= 0 {
		return error('find: chunk max_bytes must be positive')
	}
	if record.len > c.max_bytes {
		return error('find: record length ${record.len} exceeds chunk limit ${c.max_bytes}')
	}
	if c.pending_len + record.len > c.max_bytes {
		c.flush()!
	}
	c.pending.write_string(record)
	c.pending_len += record.len
}

// flush writes any buffered complete records to the underlying writer.
pub fn (mut c ChunkWriter) flush() ! {
	if c.pending_len == 0 {
		return
	}
	data := c.pending.str()
	buf := data.bytes()
	n := c.w.write(buf)!
	if n != buf.len {
		return error('find: short write (${n} of ${buf.len} bytes)')
	}
	c.pending_len = 0
}
