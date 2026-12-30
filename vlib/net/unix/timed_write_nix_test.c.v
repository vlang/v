import os
import time
import net
import net.unix

fn testsuite_begin() {
	// Relative socket names stay within sun_path even when the CI scratch path is long.
	os.chdir(os.vtmp_dir()) or { panic(err) }
}

fn socket_is_nonblocking(handle int) bool {
	flags := C.fcntl(handle, C.F_GETFL, 0)
	assert flags >= 0
	return flags & C.O_NONBLOCK != 0
}

// close_peer_if_stuck closes the peer when a timed write ignores its timeout, so the test ends.
fn close_peer_if_stuck(mut server unix.StreamConn, done chan bool, handle int) !bool {
	server.set_read_timeout(time.second)
	server.wait_for_read() or {
		server.close() or {}
		return err
	}
	// Observe the client once its large write has started, before the peer drains it.
	nonblocking := socket_is_nonblocking(handle)
	select {
		_ := <-done {
			return nonblocking
		}
		3 * time.second {
		}
	}
	server.close() or {}
	return nonblocking
}

fn test_timed_write_preserves_socket_mode() ! {
	check_timed_write(false)!
}

fn test_timed_write_preserves_caller_set_mode() ! {
	check_timed_write(true)!
}

fn check_timed_write(change_mode bool) ! {
	path := 'v_unix_timed_write_mode_${os.getpid()}.sock'
	mut listener := unix.listen_stream(path)!
	defer {
		listener.close() or {}
		os.rm(path) or {}
	}
	mut client := unix.connect_stream(path)!
	defer {
		client.close() or {}
	}
	client.sock.set_option_int(.send_buf_size, 4096)!
	mut server := listener.accept()!
	defer {
		server.close() or {}
	}
	mut nonblocking := false
	$if net_nonblocking_sockets ? {
		nonblocking = true
	}
	assert socket_is_nonblocking(client.sock.handle) == nonblocking
	if change_mode {
		nonblocking = !nonblocking
		net.set_blocking(client.sock.handle, !nonblocking)!
	}
	mut buf := []u8{len: 1}
	// An untimed write leaves the mode alone too.
	client.set_write_timeout(time.infinite)
	assert client.write_string('u')! == 1
	assert server.read(mut buf)! == 1
	assert socket_is_nonblocking(client.sock.handle) == nonblocking, 'an untimed write changed the socket mode'
	client.set_write_timeout(25 * time.millisecond)
	assert client.write_string('x')! == 1
	assert server.read(mut buf)! == 1
	assert socket_is_nonblocking(client.sock.handle) == nonblocking
	done := chan bool{cap: 1}
	watchdog := spawn close_peer_if_stuck(mut server, done, client.sock.handle)
	data := []u8{len: 2 * 1024 * 1024}
	sw := time.new_stopwatch()
	timed_out := if _ := client.write(data) {
		false
	} else {
		err.code() == net.err_timed_out_code
	}
	elapsed := sw.elapsed()
	done <- true
	during_write := watchdog.wait()!
	$if !macos {
		assert during_write == nonblocking
	}
	assert timed_out, 'expected write() to time out'
	// The watchdog closes the peer after 3 s; a write that waited for it ignored its timeout.
	assert elapsed < 2 * time.second, 'write() timed out only after ${elapsed}'
	assert socket_is_nonblocking(client.sock.handle) == nonblocking
}

struct Pair {
mut:
	listener &unix.StreamListener
	client   &unix.StreamConn
	server   &unix.StreamConn
	path     string
}

fn new_pair(name string) !Pair {
	path := 'v_unix_timed_write_${name}_${os.getpid()}.sock'
	mut listener := unix.listen_stream(path)!
	mut client := unix.connect_stream(path)!
	client.sock.set_option_int(.send_buf_size, 4096)!
	mut server := listener.accept()!
	return Pair{
		listener: listener
		client:   client
		server:   server
		path:     path
	}
}

fn (mut p Pair) close() {
	p.client.close() or {}
	p.server.close() or {}
	p.listener.close() or {}
	os.rm(p.path) or {}
}

fn read_all(mut server unix.StreamConn, len int) []u8 {
	mut got := []u8{cap: len}
	mut buf := []u8{len: 65536}
	for got.len < len {
		n := server.read(mut buf) or { break }
		got << buf[..n]
	}
	return got
}

// A timed write larger than the socket buffer resumes each partial send where the last one
// stopped, so the peer gets every byte in order.
fn test_a_large_timed_write_arrives_intact() ! {
	mut p := new_pair('intact')!
	defer {
		p.close()
	}
	len := 2 * 1024 * 1024
	data := []u8{len: len, init: u8(index % 251)}
	reader := spawn read_all(mut p.server, len)
	p.client.set_write_timeout(10 * time.second)
	assert p.client.write(data)! == len
	got := reader.wait()
	assert got.len == len
	// Comparing the arrays in the assert itself would print 2 MiB twice when it fails.
	mut first_difference := -1
	for i in 0 .. len {
		if got[i] != data[i] {
			first_difference = i
			break
		}
	}
	assert first_difference == -1, 'the peer received different bytes from offset ${first_difference}'
}

fn read_slowly(mut server unix.StreamConn) {
	mut buf := []u8{len: 4096}
	for {
		server.read(mut buf) or { return }
		time.sleep(5 * time.millisecond)
	}
}

fn write_small_until_done(mut client unix.StreamConn, done chan bool) {
	for {
		select {
			_ := <-done {
				return
			}
			else {
			}
		}
		client.write_string('b') or {}
	}
}

// A second writer on the same connection cannot make a timed write miss its deadline. On
// macOS each send switches the socket to nonblocking mode and back; if the other writer could
// switch it back to blocking during this writer's send, that send would wait for the slow
// reader to take all of it. That needs the other writer to switch back inside one send, so the
// test makes many sends per round and runs several rounds.
fn test_a_second_writer_does_not_stretch_a_timed_write() ! {
	for round in 0 .. 15 {
		two_writers_round(round)!
	}
}

fn read_in_small_steps(mut server unix.StreamConn) {
	mut buf := []u8{len: 4096}
	for {
		server.read(mut buf) or { return }
		time.sleep(time.millisecond)
	}
}

fn two_writers_round(round int) ! {
	mut p := new_pair('writers${round}')!
	defer {
		p.close()
	}
	reader := spawn read_in_small_steps(mut p.server)
	p.client.set_write_timeout(300 * time.millisecond)
	stop := chan bool{cap: 1}
	other := spawn write_small_until_done(mut p.client, stop)
	data := []u8{len: 8 * 1024 * 1024}
	sw := time.new_stopwatch()
	timed_out := if _ := p.client.write(data) {
		false
	} else {
		err.code() == net.err_timed_out_code
	}
	elapsed := sw.elapsed()
	stop <- true
	other.wait()
	p.client.close() or {}
	reader.wait()
	assert timed_out, 'round ${round}: an 8 MiB write to a slow reader did not time out after ${elapsed}'
	assert elapsed < 2 * time.second, 'round ${round}: the write timed out only after ${elapsed}'
}

// One deadline covers the whole write: a peer that keeps reading slowly does not extend it.
fn test_a_timed_write_keeps_one_deadline_across_partial_sends() ! {
	mut p := new_pair('deadline')!
	defer {
		p.close()
	}
	reader := spawn read_slowly(mut p.server)
	p.client.set_write_timeout(200 * time.millisecond)
	data := []u8{len: 4 * 1024 * 1024}
	sw := time.new_stopwatch()
	timed_out := if _ := p.client.write(data) {
		false
	} else {
		err.code() == net.err_timed_out_code
	}
	elapsed := sw.elapsed()
	// Shutting the client down ends the reader's loop with EOF.
	p.client.close() or {}
	reader.wait()
	assert timed_out, 'a 4 MiB write to a slow reader did not time out after ${elapsed}'
	assert elapsed < 2 * time.second, 'the write timed out only after ${elapsed}'
}
