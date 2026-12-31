module ftp

import net
import io
import time

// test_get_host_ip_from_dtp_message_rejects_short_field_list checks that a
// PASV reply with fewer than six comma-separated fields does not panic.
// is_dtp_message_valid only checks for the presence of `(`, `)` and `,`, so
// e.g. `227 Entering Passive Mode (1,2)` reaches the parser.
// See https://github.com/vlang/v/issues/30176
fn test_get_host_ip_from_dtp_message_rejects_short_field_list() {
	ip, port := get_host_ip_from_dtp_message('227 Entering Passive Mode (1,2)')
	assert ip == '' && port == 0
	// the documented shape still parses
	host, pport := get_host_ip_from_dtp_message('227 Entering Passive Mode (209,132,183,61,48,218)')
	assert host == '209.132.183.61'
	assert pport == 48 * 256 + 218
}

// test_read_skips_short_continuation_lines checks that a blank line inside a
// multi-line reply does not panic the reader with an out-of-range slice.
// See https://github.com/vlang/v/issues/30176
fn test_read_skips_short_continuation_lines() {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	port := listener.addr()!.port()!
	mut sender := spawn fn (mut listener net.TcpListener) ! {
		mut conn := listener.accept()!
		defer { conn.close() or {} }
		conn.set_write_timeout(2 * time.second)
		conn.write_string('220-Welcome\r\n\r\n2\r\n22\r\n999 other\r\n220+ not finished\r\n220 ready\r\n')!
	}(mut listener)
	mut zftp := new()
	assert zftp.connect('127.0.0.1:${port}')!
	zftp.close() or {}
	sender.wait()!
}

fn test_pasv_rejects_malformed_or_out_of_range_fields() {
	for value in ['', '(1,2)', '(1,2,3,4,5)', '(1,2,3,4,5,6,7)', '(1,2,3,4,5,)', ')1,2,3,4,5,6(',
		'(1,2,3,4,5,6', '(1,2,3,4,5,256)', '(256,2,3,4,5,6)', '(-1,2,3,4,5,6)', '(a,2,3,4,5,6)',
		'(1,2,3,4,5,6x)', '(1,2,3,4,5,99999999999999999999)'] {
		ip, port := get_host_ip_from_dtp_message(value)
		assert ip == '' && port == 0, value
	}
	ip, port := get_host_ip_from_dtp_message('227 Entering Passive Mode (255,0,128,1,255,255)')
	assert ip == '255.0.128.1'
	assert port == 65535
	if _ := new_dtp('227 Entering Passive Mode (1,2)') {
		assert false, 'malformed passive reply must be rejected before dialing'
	} else {
		assert err.msg() == 'Bad message'
	}
}

// cd must surface a denied or unexpected server reply instead of silently
// succeeding, and must still accept the success codes.
fn test_cd_reports_denied_and_unexpected_replies() ! {
	for reply_text, should_fail in {
		'250 directory changed':      false
		'200 directory changed':      false
		'550 no such directory':      true
		'500 command not understood': true
	} {
		mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
		port := listener.addr()!.port()!
		server := spawn fn (mut listener net.TcpListener, reply_text string) {
			mut conn := listener.accept() or { return }
			defer { conn.close() or {} }
			conn.write_string('220 ready\r\n') or { return }
			for {
				line := conn.read_line()
				if line == '' {
					return
				}
				if line.starts_with('CWD ') {
					conn.write_string('${reply_text}\r\n') or { return }
					return
				}
			}
		}(mut listener, reply_text)
		mut zftp := new()
		assert zftp.connect('127.0.0.1:${port}')!
		if should_fail {
			if _ := zftp.cd('/missing') {
				assert false, 'cd must fail for "${reply_text}"'
			}
		} else {
			zftp.cd('/tmp')!
		}
		zftp.conn.close() or {}
		server.wait()
		listener.close() or {}
	}
}

fn check_for_network(tname string) ? {
	_ = tname
	$if !network ? {
		eprintln('> skipping ${tname:-20}, since `-d network` is not passed')
		return none
	}
}

fn run_ftp_client_test(server string) ! {
	mut zftp := new()
	defer { zftp.close() or {} }
	connect_result := zftp.connect(server)!
	assert connect_result
	println('> connected to ${server}')
	login_result := zftp.login('ftp', 'ftp')!
	assert login_result
	pwd := zftp.pwd()!
	assert pwd.len > 0
	zftp.cd('/')!
	dir_list1 := zftp.dir()!
	assert dir_list1.len > 0
}

fn test_ftp_client() {
	check_for_network(@FN) or { return }
	// This test uses a third-party FTP server. Protocol and response assertions
	// still fail, while transport outages should not make CI fail.
	server := 'ftp.sunet.se:21'
	run_ftp_client_test(server) or {
		eprintln('> skipping test_ftp_client: external FTP request to ${server} failed: ${err}')
	}
}

fn run_ftp_get_test(server string) ! {
	mut zftp := new()
	defer { zftp.close() or {} }
	connect_result := zftp.connect(server)!
	assert connect_result
	println('> connected to ${server}')
	login_result := zftp.login('ftp', 'ftp')!
	assert login_result
	pwd := zftp.pwd()!
	assert pwd.len > 0
	mut txt := zftp.get('robots.txt')!
	assert txt[0] == 35 // first byte is # char
	zftp.pwd()!
	zftp.cd('pub')!
	zftp.cd('..')!
	zftp.get('robots.txt')!
}

fn test_ftp_get() {
	check_for_network(@FN) or { return }
	server := 'ftp.sunet.se:21'
	run_ftp_get_test(server) or {
		eprintln('> skipping test_ftp_get: external FTP request to ${server} failed: ${err}')
	}
}

fn test_pwd_replies() ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	port := listener.addr()!.port()!
	server := spawn fn (mut listener net.TcpListener) ! {
		mut conn := listener.accept()!
		defer { conn.close() or {} }
		conn.set_read_timeout(3 * time.second)
		conn.write_string('220 ready\r\n')!
		for reply in ['257 "/a""b" is current directory', '530 Login required', '257 "unfinished'] {
			assert conn.read_line().trim_space() == 'PWD'
			conn.write_string('${reply}\r\n')!
		}
	}(mut listener)
	mut client := new()
	assert client.connect('127.0.0.1:${port}')!
	defer { client.conn.close() or {} }
	assert client.pwd()! == '/a"b'
	for _ in 0 .. 2 {
		if path := client.pwd() {
			assert false, 'unexpected path: ${path}'
		}
	}
	server.wait()!
}

fn serve_transfer(mut listener net.TcpListener, listing bool, start int, finish int) ! {
	mut conn := listener.accept()!
	defer { conn.close() or {} }
	conn.set_read_timeout(3 * time.second)
	conn.write_string('220 ready\r\n')!
	mode := if listing { 'TYPE A' } else { 'TYPE I' }
	assert conn.read_line().trim_space() == mode
	conn.write_string('200 type set\r\n')!
	assert conn.read_line().trim_space() == 'PASV'
	mut passive := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { passive.close() or {} }
	passive.set_accept_timeout(3 * time.second)
	port := passive.addr()!.port()!
	conn.write_string('227 passive (127,0,0,1,${port / 256},${port % 256})\r\n')!
	mut data := passive.accept()!
	command := if listing { 'NLST' } else { 'RETR file.bin' }
	assert conn.read_line().trim_space() == command
	conn.write_string('${start} transfer\r\n')!
	if start == 550 {
		defer { data.close() or {} }
		data.set_read_timeout(3 * time.second)
		mut buf := []u8{len: 1}
		data.read(mut buf) or {
			assert err is io.Eof
			return
		}
		return error('expected the client to close the denied data connection')
	}
	if listing {
		data.write_string('old.txt\r\n a file: 1 \r\nlast.txt\n')!
	} else {
		data.write([u8(0), 10, 255])!
	}
	data.close()!
	conn.write_string('${finish} finished\r\n')!
}

fn test_passive_transfers() ! {
	for listing in [true, false] {
		for replies in [[125, 250], [150, 226], [550, 0], [150, 426]] {
			start, finish := replies[0], replies[1]
			mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
			defer { listener.close() or {} }
			port := listener.addr()!.port()!
			server := spawn serve_transfer(mut listener, listing, start, finish)
			mut client := new()
			assert client.connect('127.0.0.1:${port}')!
			defer { client.conn.close() or {} }
			if finish in [0, 426] {
				if listing {
					if _ := client.dir() {
						assert false
					}
				} else {
					if _ := client.get('file.bin') {
						assert false
					}
				}
			} else if listing {
				assert client.dir()! == ['old.txt', ' a file: 1 ', 'last.txt']
			} else {
				assert client.get('file.bin')! == [u8(0), 10, 255]
			}
			server.wait()!
		}
	}
}
