# bytes

`bytes` provides manipulation helpers for raw byte arrays (`[]u8`). All searches,
offsets, separators, and cutsets operate on bytes. NUL bytes and invalid UTF-8 are
preserved. Functions that return arrays make independent copies of their results.

`to_lower` and `to_upper` convert ASCII letters only. `trim_space` removes the ASCII
space, tab, newline, carriage return, form feed, and vertical tab bytes. These
functions do not perform Unicode case conversion or Unicode whitespace trimming.

```v
import bytes

assert bytes.contains([u8(1), 2, 3], [u8(2), 3])
assert bytes.join([[u8(1)], [u8(2)]], [u8(0)]) == [u8(1), 0, 2]
assert bytes.split_n([u8(1), 2, 3], []u8{}, 2) == [[u8(1)], [u8(2), 3]]
assert bytes.replace([u8(1), 2], []u8{}, [u8(0)], -1) == [u8(0), 1, 0, 2, 0]
```

## Empty separators and counts

- `count(s, [])` counts every byte boundary, including both ends: `s.len + 1`.
- `replace(s, [], replacement, n)` inserts at those same boundaries. A negative `n`
  replaces every match, zero replaces none, and a positive `n` limits the replacements.
- `split(s, [])` returns individual bytes. Splitting empty input with an empty
  separator returns no parts. With a nonempty separator, it returns one empty part.
- `split_after` includes each separator in the preceding part and omits the trailing
  empty part. An empty separator returns one copy of the whole input.
- `split_n` returns no parts for `n == 0` and all parts for `n < 0`. For positive `n`,
  it returns at most `n` parts and keeps the unsplit remainder in the last part.
- `repeat` returns an empty array for a nonpositive count or empty input.

Empty-separator behavior is byte-oriented even for UTF-8 text. For example, the
two bytes encoding `é` count as two bytes, not one character.

`count` panics if its result exceeds the maximum `int`. `join`, `repeat`, and `replace`
panic if their result length exceeds that limit, before allocating the result.

## In-memory streams

`bytes.new_buffer()` creates an empty growable `Buffer`;
`bytes.new_buffer_with_bytes(b)` creates one holding a copy of `b`.
`bytes.new_reader(b)` creates a read-only `Reader` over a copy of `b`.
Both types are in-memory streams that implement the unified `io` interfaces:

- `Buffer` implements `io.Reader`, `io.Writer`, `io.ReaderWriter`, `io.Seeker`,
  `io.RandomReader`, `io.RandomWriter`, `io.RandomReadWriter`, `io.Peeker`,
  `io.ByteReader`, `io.Resetter`, `io.Sized`, `io.Bytes`, `io.Closer` and their
  composite interfaces such as `io.ReadWriteSeekCloser`.
- `Reader` implements `io.Reader`, `io.Seeker`, `io.RandomReader`, `io.Peeker`,
  `io.ByteReader`, `io.Sized`, `io.Bytes`, `io.Closer` and `io.ReadCloser`.

`read` fills the caller's buffer with unread bytes and reports `io.Eof` once
drained. `read_byte` returns `io.Eof` on an empty buffer or reader.
`peek(n)` returns a copy of up to `n` unread bytes without moving the cursor,
and errors only for negative `n`.
`read_from(pos, mut buf) !int` reads at `pos` without moving the sequential
cursor and returns 0 at or past the end. `seek` repositions the cursor;
`Buffer.seek`, `Buffer.read_from` and `Buffer.write_to` use positions relative
to the unread window (offset 0 is the current read cursor), because consumed
prefixes may be reclaimed. `Reader.seek` and `Reader.read_from` use absolute
offsets into the input slice. `close()` is a no-op and idempotent. `Buffer.reset()`
discards all contents; `Reader.reset(b)` replaces the data with a copy of `b`.

```v
import bytes
import io

mut buf := bytes.new_buffer()
io.write_all(mut buf, 'hello'.bytes())!
assert io.read_all(reader: buf, read_to_end_of_stream: true)! == 'hello'.bytes()
mut r := bytes.new_reader('world'.bytes())
mut out := bytes.new_buffer()
io.cp(mut r, mut out)!
assert out.str() == 'world'
```
