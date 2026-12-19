// vtest retry: 2
// vtest build: !windows && !sanitize-memory-clang
// !windows: fasthttp.Server.run is not implemented on windows yet.
// !sanitize-memory-clang: each request hashes the 16 MB file for its ETag before
// the headers go out; under MemorySanitizer the hashes can outlast the
// clients' 10 second read timeout (CI saw no headers, 3 retries).
import net
import os
import time
import veb

// Regression test for https://github.com/vlang/v/issues/32322: concurrent
// downloads of a large static file were cut short once the whole transfer took
// longer than the server timeout, even though every client kept reading.
const exit_after = 60 * time.second

const server_timeout_in_seconds = 2

const static_dir = os.join_path(os.vtmp_dir(), 'veb_static_concurrent_download_${os.getpid()}')

const big_file_size = 16 * 1024 * 1024

const nr_clients = 4

// Each client has a small receive buffer and reads at most chunk_size bytes per
// pause, so the server always waits for socket space, and one download takes
// about 5 seconds: well over the server timeout, while every pause, and the time
// a worker spends hashing the file for its ETag, stay well under it.
const chunk_size = 64 * 1024

const chunk_pause = 20 * time.millisecond

pub struct App {
	veb.StaticHandler
mut:
	started chan bool
}

pub fn (mut app App) before_accept_loop() {
	app.started <- true
}

pub fn (mut app App) index(mut ctx Context) veb.Result {
	return ctx.text('index')
}

pub struct Context {
	veb.Context
}

fn start_server() !int {
	spawn fn () {
		time.sleep(exit_after)
		assert false, 'timeout reached!'
		exit(1)
	}()
	os.mkdir_all(static_dir)!
	mut content := []u8{len: big_file_size}
	for i in 0 .. content.len {
		content[i] = u8(i * 7 + i / 4096)
	}
	os.write_file_array(os.join_path(static_dir, 'big.bin'), content)!
	mut app := &App{}
	app.handle_static(static_dir, true)!
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := int(listener.addr()!.port()!)
	listener.close()!
	spawn veb.run_at[App, Context](mut app,
		port:               port
		family:             .ip
		timeout_in_seconds: server_timeout_in_seconds
	)
	_ := <-app.started
	return port
}

fn testsuite_end() {
	os.rmdir_all(static_dir) or {}
}

struct DownloadResult {
	body_len       int // body bytes that arrived before the server closed the connection
	content_length int // the announced Content-Length
}

fn slow_download(port int) !DownloadResult {
	mut conn := net.dial_tcp('127.0.0.1:${port}')!
	defer {
		conn.close() or {}
	}
	conn.sock.set_option_int(.receive_buf_size, chunk_size)!
	conn.set_read_timeout(10 * time.second)
	conn.write_string('GET /big.bin HTTP/1.1\r\nHost: 127.0.0.1\r\nConnection: close\r\n\r\n')!
	mut buf := []u8{len: chunk_size}
	mut head := []u8{}
	mut header_len := -1
	mut content_length := -1
	mut body_len := 0
	for {
		n := conn.read(mut buf) or { break }
		if n <= 0 {
			break
		}
		if header_len < 0 {
			head << buf[..n]
			idx := head.bytestr().index('\r\n\r\n') or { -1 }
			if idx >= 0 {
				header_len = idx + 4
				headers := head[..idx].bytestr().to_lower()
				for line in headers.split('\r\n') {
					if line.starts_with('content-length:') {
						content_length = line.all_after(':').trim_space().int()
					}
				}
				body_len = head.len - header_len
			}
		} else {
			body_len += n
		}
		time.sleep(chunk_pause)
	}
	return DownloadResult{
		body_len:       body_len
		content_length: content_length
	}
}

fn test_concurrent_slow_downloads_of_a_large_static_file_are_complete() ! {
	port := start_server()!
	mut threads := []thread !DownloadResult{}
	for _ in 0 .. nr_clients {
		threads << spawn slow_download(port)
	}
	for t in threads {
		res := t.wait() or {
			assert false, 'download failed: ${err}'
			return
		}
		assert res.content_length == big_file_size
		assert res.body_len == big_file_size
	}
}
