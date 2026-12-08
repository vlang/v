## Description

`io.string_reader` provides `StringReader`, which reads from an upstream
`io.Reader` into a `strings.Builder` and gives random access to the buffered
text.

- `StringReader.new(params)` creates a reader; `StringReaderParams` configures
  the upstream reader and the initial buffer.
- `read(mut buf)`, `read_string(n)`, `read_bytes(n)`, `read_line(config)` and
  `read_all(read_till_end_of_stream)` consume data, filling the buffer on
  demand (`fill_buffer`, `fill_buffer_until`).
- `get_string()`, `get_data()`, `get_string_part(start, n)` and
  `get_part(start, n)` inspect the buffered data without consuming it.
- `flush()` empties the buffer and `free()` releases it.

`end_of_stream` reports whether the upstream reader is exhausted.
