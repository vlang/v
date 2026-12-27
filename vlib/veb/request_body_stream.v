module veb

import io
import net.http

interface StreamRequestBodyApp {
	wants_stream_request_body(req &http.Request) bool
}

struct RequestBodyExpectationError {
	Error
}

fn (_ RequestBodyExpectationError) msg() string {
	return 'unsupported request body expectation'
}

// RequestBodyReader reads a streamed HTTP request body during request dispatch.
// It reports io.Eof only after the complete body and any chunk trailers have arrived.
@[heap]
pub struct RequestBodyReader {
	reader  &io.BufferedReader
	writer  io.Writer
	limit   int
	chunked bool
mut:
	remaining        int
	consumed         int
	started_chunk    bool
	complete         bool
	active           bool = true
	continue_pending bool
	failure          ?IError
}

// request_body_reader returns the streaming body selected by the application's
// wants_stream_request_body hook. Read it synchronously
// during dispatch. veb closes the connection after responding to a streamed request.
pub fn (ctx &Context) request_body_reader() ?&RequestBodyReader {
	if ctx.body_stream == nil || !ctx.body_stream.active {
		return none
	}
	return ctx.body_stream
}

fn new_request_body_reader(reader &io.BufferedReader, mut writer io.Writer, header http.Header, limit int) !&RequestBodyReader {
	length := request_content_length(header)!
	encoding := header.values(.transfer_encoding)
	if encoding.len > 0 && (encoding.len != 1 || encoding[0].trim_space().to_lower() != 'chunked') {
		return error('unsupported request body transfer encoding')
	}
	if limit > 0 && length > limit {
		return RequestBodyLimitError{}
	}
	expect := header.values(.expect)
	if expect.len > 0 && (expect.len != 1 || expect[0].trim_space().to_lower() != '100-continue') {
		return RequestBodyExpectationError{}
	}
	chunked := encoding.len != 0
	return &RequestBodyReader{
		reader:           reader
		writer:           writer
		limit:            limit
		chunked:          chunked
		remaining:        length
		complete:         !chunked && length == 0
		continue_pending: expect.len != 0
	}
}

// read copies up to buf.len decoded body bytes, or returns an error if the
// client disconnects before the request body is complete.
pub fn (mut stream RequestBodyReader) read(mut buf []u8) !int {
	if !stream.active {
		return error('request body is only readable during dispatch')
	}
	if failure := stream.failure {
		return failure
	}
	if stream.complete {
		return io.Eof{}
	}
	if buf.len == 0 {
		return 0
	}
	n := stream.read_body(mut buf) or {
		failure := if err is io.Eof { error('incomplete request body') } else { err }
		stream.failure = failure
		return failure
	}
	if n == 0 {
		return io.Eof{}
	}
	return n
}

fn (mut stream RequestBodyReader) read_body(mut buf []u8) !int {
	if stream.continue_pending {
		mut writer := stream.writer
		writer.write('HTTP/1.1 100 Continue\r\n\r\n'.bytes())!
		stream.continue_pending = false
	}
	mut reader := stream.reader
	if stream.chunked && stream.remaining == 0 {
		if stream.started_chunk {
			mut delimiter := []u8{len: 2}
			read_exact_bytes(mut reader, mut delimiter)!
			if delimiter[0] != `\r` || delimiter[1] != `\n` {
				return error('invalid chunk delimiter')
			}
		}
		size_line := read_stream_chunk_line(mut reader, 8192)!
		size := parse_request_chunk_size(size_line)!
		if size == 0 {
			read_request_body_trailers(mut reader)!
			stream.complete = true
			return 0
		}
		if size > max_int - stream.consumed || (stream.limit > 0 && size > stream.limit - stream.consumed) {
			return RequestBodyLimitError{}
		}
		stream.remaining = size
		stream.started_chunk = true
	}
	len := if stream.remaining < buf.len { stream.remaining } else { buf.len }
	n := reader.read(mut buf[..len])!
	if n <= 0 {
		return error('incomplete request body')
	}
	stream.remaining -= n
	stream.consumed += n
	if !stream.chunked && stream.remaining == 0 {
		stream.complete = true
	}
	return n
}

fn write_request_stream_error(mut writer io.Writer, err IError) {
	mut response := request_read_error_response(err)
	response.header.set(.connection, 'close')
	writer.write(response.bytes()) or {}
}

fn read_stream_chunk_line(mut reader io.BufferedReader, limit int) !string {
	line := reader.read_line(delim: `\r`, max_len: if limit > 2 { limit - 2 } else { 1 })!
	if line.len + 2 > limit || reader.read_byte()! != `\n` || line.contains('\n') {
		return error('invalid request body chunk line')
	}
	return line
}

fn read_request_body_trailers(mut reader io.BufferedReader) ! {
	mut remaining := 8192
	for remaining >= 2 {
		line := read_stream_chunk_line(mut reader, remaining)!
		if line == '' {
			return
		}
		remaining -= line.len + 2
	}
	return error('request body trailers exceed the limit')
}
