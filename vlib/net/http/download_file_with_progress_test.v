module http

import net
import os

// download_file_with_progress writes each body byte once. On Windows it used to
// pass response.body to the downloader again after the streamed chunks: a small
// file came out twice, and a large one with its first 64 KiB (the default
// stop_copying_limit) appended.

fn serve_download_once(mut listener net.TcpListener, response string) {
	mut conn := listener.accept() or { return }
	defer {
		conn.close() or {}
	}
	mut buf := []u8{len: 4096}
	for {
		n := conn.read(mut buf) or { return }
		if n <= 0 {
			return
		}
		if buf[..n].bytestr().contains('\r\n\r\n') {
			break
		}
	}
	conn.write(response.bytes()) or {}
}

fn check_download(name string, body string, response string) ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := listener.addr()!.port()!
	spawn fn [mut listener, response] () {
		serve_download_once(mut listener, response)
	}()
	path := os.join_path(os.vtmp_dir(), 'download_file_with_progress_${os.getpid()}_${name}')
	defer {
		os.rm(path) or {}
	}
	download_file_with_progress('http://127.0.0.1:${port}/${name}', path,
		downloader: &SilentStreamingDownloader{}
	)!
	saved := os.read_file(path)!
	assert saved.len == body.len, name
	assert saved == body, name
}

fn test_download_file_with_progress_writes_each_byte_once() {
	small := 'a small file\n'
	check_download('small', small, 'HTTP/1.1 200 OK\r\nContent-Length: ${small.len}\r\nConnection: close\r\n\r\n${small}')!
	// Longer than the default stop_copying_limit (65536), so response.body is cut short.
	large := 'abcdefghijklmnopqrstuvwxyz'.repeat(4000)
	check_download('large', large, 'HTTP/1.1 200 OK\r\nContent-Length: ${large.len}\r\nConnection: close\r\n\r\n${large}')!
	chunked := 'Wikipedia!'
	check_download('chunked', chunked, 'HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n4\r\nWiki\r\n6\r\npedia!\r\n0\r\n\r\n')!
}
