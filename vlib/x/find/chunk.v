module find

import io
import strings

// ChunkWriter accumulates complete records and flushes them to an `io.Writer`
// in bounded chunks, never splitting a record across writes. It lets streaming
// search consumers emit results while a traversal is still running, without
// buffering the full result set.
pub struct ChunkWriter {
mut:
	w         io.Writer
	max_bytes int
	pending   strings.Builder
	failed    bool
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
	if c.failed {
		return error('find: previous chunk write failed')
	}
	if c.max_bytes <= 0 {
		return error('find: chunk max_bytes must be positive')
	}
	if record.len > c.max_bytes {
		return error('find: record length ${record.len} exceeds chunk limit ${c.max_bytes}')
	}
	if record.len > c.max_bytes - c.pending.len {
		c.flush()!
	}
	c.pending.write_string(record)
}

// flush writes the buffered records in a single call. After a short or failed
// write the sink may contain a partial record. Further writes and flushes fail.
pub fn (mut c ChunkWriter) flush() ! {
	if c.failed {
		return error('find: previous chunk write failed')
	}
	if c.pending.len == 0 {
		return
	}
	n := c.w.write(c.pending) or {
		c.failed = true
		return err
	}
	if n != c.pending.len {
		c.failed = true
		return error('find: short write (${n} of ${c.pending.len} bytes)')
	}
	c.pending.clear()
}
