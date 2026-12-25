## Description

`io` provides common interfaces for buffered reading/writing of data, plus
in-memory streams, combinators and helpers that share those interfaces.

## Unified interface hierarchy

The base stream contracts are `Reader`, `Writer` and `Seeker` (`pos i64,
mode os.SeekMode`); `io.SeekMode` is an alias for `os.SeekMode`. Positioned
I/O is described by `RandomReader` (`read_from(pos u64, mut buf []u8) !int`)
and `RandomWriter` (`write_to(pos u64, buf []u8) !int`). Neither positioned
method moves the sequential cursor, and a positioned read returns 0 at or
past the end of the stream.

Optional capabilities are grouped into small interfaces:

- `Closer`: `close()` releases a handle; it returns nothing and is idempotent
  for in-memory streams.
- `Flusher`: `flush() !` forwards buffered bytes to the underlying writer.
- `Peeker`: `peek(n int) ![]u8` inspects up to `n` upcoming bytes without
  advancing; a negative `n` is an error, and fewer than `n` available bytes
  return the available bytes or `Eof`.
- `ByteReader`: `read_byte() !u8` consumes one byte.
- `StringWriter`: `write_string(s string) !int` writes a UTF-8 string.
- `Resetter`: `reset()` returns a stream to an empty initial state.
- `Sized`: `len() int` reports the remaining readable bytes.
- `Bytes`: `bytes() []u8` exposes the readable bytes; implementations decide
  whether the result is a copy or a view.

Composite interfaces combine the contracts: `ReaderWriter`, `ReadCloser`,
`WriteCloser`, `ReadWriteCloser`, `ReadWriteSeeker`, `ReadWriteSeekCloser` and
`RandomReadWriter`. Passing a concrete value to a function that takes one of
these interfaces checks conformance at compile time.

```v
import io

fn consume(mut r io.ReadCloser) ![]u8 {
	defer {
		r.close()
	}
	return io.read_all(reader: r, read_to_end_of_stream: true)
}

mut reader := io.new_string_reader('hello')
assert consume(mut reader)! == 'hello'.bytes()
```

## EOF, close and flush contracts

`Reader.read` reports `io.Eof` when the stream ends. `io.read_all` stops on
`io.Eof` and propagates every other reader error; `cp`, `copy`, `copy_n`,
`copy_buffer` and `multi_reader` likewise treat EOF as normal completion and
pass other errors through. Because `os.File` still uses its legacy `os.Eof`,
these helpers accept both `io.Eof` and `os.Eof`. Callers can check for EOF with
`err is io.Eof` (or `err is os.Eof` for raw `os.File` reads); `BufferedReader`
treats any upstream read error as end of stream.

`close()` is idempotent on in-memory buffers, readers, byte buffers and pipes,
and makes subsequent reads and writes fail. Pipe ends also provide
`close_with_error(err)` to wake blocked operations with a custom error.
`Flusher.flush() !` is a no-op for in-memory files that commit writes
immediately, and ensures all buffered bytes reach the destination for
`BufferedWriter`.

## Copying bytes and streams

`copy_bytes(mut dst, src)` copies `min(dst.len, src.len)` bytes and returns that
count. It leaves the destination length unchanged, ignores unused capacity, and
supports overlapping slices. It can also be stored in a function value.

```v
import io

mut bytes := 'abcdef'.bytes()
assert io.copy_bytes(mut bytes[2..], bytes[..4]) == 4
assert bytes.bytestr() == 'ababcd'
```

`cp(mut src, mut dst, params CopySettings)!` copies from a `Reader` into a
`Writer` until the reader reports `io.Eof`, delegating to `copy_buffer`. A
nonpositive `params.buffer_size` falls back to a 32 KiB buffer.

`copy(mut dst, mut src)!` copies from a `Reader` into a `Writer` until the
reader reports `io.Eof`. It returns the total byte count on success and uses a
32 KiB buffer. `copy_buffer(mut dst, mut src, mut buffer)!` uses the supplied
buffer instead. An empty buffer is replaced with a 32 KiB buffer; a nonempty
buffer keeps its length.

`copy_n(mut dst, mut src, n)!` copies exactly `n` bytes without reading beyond
that limit. If `n <= 0`, it returns zero without reading or writing. Early
`io.Eof` returns an unexpected-EOF error.

All stream helpers handle short reads and retry short writes. Negative or
oversized counts, zero-byte reads, and zero-byte writes return errors. A
zero-byte read is a no-progress error, not a completed stream. Other reader
and writer errors propagate unchanged, including a writer's `io.Eof`. Errors
may leave partial output in the writer; the result carries a byte count only
on success.

## Synchronous pipes

`pipe()` returns a connected `PipeReader` and `PipeWriter`. A nonempty read
waits for data or a close. A nonempty write waits until one or more reads
consume all its bytes; parallel writes are serialized. Run the producer and
consumer in separate workers. Reads, writes, and closes may run concurrently.
Do not modify a write's input while it runs.

Closing the writer makes reads return `io.Eof`; `close_with_error(err)`
supplies another error. Closing the reader makes writes fail, forwarding its
custom error while the writer is open. An operation on its own closed end
returns a pipe-closed error. Each end retains its first close error, and
closing either end wakes blocked operations. An interrupted write may have
already delivered some bytes; `!int` carries a count only on success. Empty
reads and writes are no-ops that return zero, even after a close.

## Discarding output

`Discard` implements `Writer` by accepting every byte without storing data.
Writes never fail and return the input length, including zero for an empty
input. Copy `io.discard` to a mutable local, or construct `io.Discard{}`, when
a writer is required.

```v
import io

mut sink := io.discard
assert sink.write('ignored'.bytes())! == 7
```

## ByteBuffer

`new_byte_buffer(capacity)` creates a growable cursor-based buffer. `put_u8`,
`put_u16_be`/`put_u16_le`, `put_u32_be`/`put_u32_le`, `put_u64_be`/`put_u64_le`,
and `put_bytes` append values. Corresponding `get_*` methods consume bytes and
return errors on underflow, including negative or oversized byte counts,
without moving the cursor.

`flip()` and `rewind()` reset the read cursor to the start. `compact()`
discards consumed bytes, and `clear()` discards all bytes. `remaining()` counts
unread bytes; `len()` counts all buffered bytes. There is no separate limit or
write mode: puts always append and reads consume the region from the cursor
through the current length. `ByteBuffer` also implements `Reader`, `Writer`,
`Seeker`, `RandomReader`, `RandomWriter`, `Sized`, `Bytes`, `Resetter`,
`Closer` and their composite interfaces.

`new_string_reader(s)` returns a `StringReader` over the bytes of `s`; `len()`
counts unread bytes, `reset(s)` restarts it on a new string, and `read`
reports `io.Eof` at the end. `limited_reader` and `section_reader` cap the
remaining bytes without changing the caller's buffer length. `tee_reader`
mirrors read bytes and reports write errors or short writes. `multi_reader`
advances only at `io.Eof`; it preserves other errors and zero-byte reads from
the current reader. Reader combinators reject negative counts or counts larger
than the buffer. `read_full` fills the buffer, propagates reader errors, and
errors on a zero-byte read. `read_byte` reads one byte. `BufferedReader.unread_byte`
permits one undo of a successful buffered `read_byte`; another read operation,
peek, or failed read clears that permission.

`read_exact(mut reader, mut buffer)!` fills the supplied buffer across short
reads. An empty buffer succeeds without reading. Early `io.Eof` or a
zero-byte read returns `io.Eof`; other reader errors propagate. Negative
counts or counts larger than the remaining buffer return errors. A failure
may leave the bytes read so far in the buffer.

`BufferedReader.lines()` produces a `LineIterator`; `next()` returns a line
without its newline delimiter and handles CRLF and a final line without a
newline. Iteration ends with `none` at EOF or any read error. The iterator
uses the original reader, which must remain valid until iteration finishes.
`Seeker` describes `seek(position, os.SeekMode)!`; `os.File` implements it.

## In-memory streams and filesystems

`bytes.new_buffer()` creates a growable `bytes.Buffer`; `bytes.new_reader(b)`
creates a read-only `bytes.Reader` over a copy of `b`. Both implement the
unified `io.Reader` contract and report `io.Eof` when drained.
`io.new_buffered_reader` wraps any `Reader`, and `io.new_buffered_writer`
wraps any `Writer`; call `flush()` on the latter to forward buffered bytes.
`io.make_readerwriter(r, w)` combines a separate reader and writer into one
`ReaderWriter`.

`io.fs.new_mem_fs()` creates a writable in-memory filesystem. Use `create(name)`
to create or truncate a file and obtain a handle, `open(name)` to open an
existing file or directory, `write_file(name, data)` for an atomic write, and
`read_file(name)` for a copy of its bytes. `mkdir`, `read_dir`, `stat`, `glob`
and `sub` cover directory operations. `MemFile` implements `fs.File`,
`fs.ReadDirFile`, `Reader`, `Writer`, `Seeker`, `RandomReader`, `RandomWriter`,
`Flusher`, `Peeker`, `ByteReader`, `Sized`, `Closer` and their composite
interfaces; its `close()` is idempotent and `flush()` is a no-op because writes
commit immediately.
`io.fs.os_file(f)` adapts an existing `os.File` to `fs.File`.

## Writing strings and bytes

`write_string(mut writer, text)!` writes a string through a `Writer`. It calls
`write` once and returns the writer's byte count or error, including a short
count without retrying. Counts refer to UTF-8 bytes, not Unicode characters.
Empty strings are passed to the writer too.

`write_all(mut writer, buf)!` writes every byte of `buf`, retrying short writes.
Zero, negative, or oversized write counts return an error, and other writer
errors propagate unchanged. A failure may leave partial output in the writer.
`write_byte(mut writer, c)!` writes a single byte through any `Writer`, using
a one-byte buffer and validating the returned count.

```v
import io
import strings

mut buffer := strings.new_builder(16)
assert io.write_string(mut buffer, 'hello')! == 5
io.write_all(mut buffer, ' world'.bytes())!
io.write_byte(mut buffer, `!`)!
assert buffer.str() == 'hello world!'
```
