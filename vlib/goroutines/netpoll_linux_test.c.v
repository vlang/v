// vtest build: !true // the goroutines module is experimental; run manually:
// v -use-coroutines -gc none -enable-globals test vlib/goroutines/netpoll_linux_test.c.v
//
// The epoll poller is Linux-only, and the interesting paths need -use-coroutines.
// Without the flag the wait must report .not_supported so callers can poll.
module goroutines

import os
import time

#include <sys/socket.h>

fn C.socketpair(domain int, typ int, protocol int, sockets &int) int

// netpoll_socket_pair returns the two ends of a connected stream socket pair.
fn netpoll_socket_pair() (int, int) {
	// `socketpair` fills a C `int[2]`, which is a V `[2]i32`, not a `[2]int`.
	mut sockets := [2]i32{}
	if C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) != 0 {
		panic('socketpair failed')
	}
	return int(sockets[0]), int(sockets[1])
}

fn test_netpoll_outside_coroutine_is_not_supported() {
	read_fd, write_fd := netpoll_socket_pair()
	defer {
		os.fd_close(read_fd)
		os.fd_close(write_fd)
	}
	assert netpoll_wait(read_fd, .read, 100 * time.millisecond) == .not_supported
}

$if is_coroutine ? {
	fn netpoll_probe_reader(read_fd int, results chan string) {
		result := netpoll_wait(read_fd, .read, 5 * time.second)
		if result != .ready {
			results <- 'wait:${result}'
			return
		}
		payload, _ := os.fd_read(read_fd, 8)
		results <- 'read:${payload}'
	}

	fn netpoll_probe_writer(write_fd int) {
		sleep_local(30 * time.millisecond)
		os.fd_write(write_fd, 'ok')
	}

	fn netpoll_probe_ticker(ticks chan int) {
		for _ in 0 .. 200 {
			sleep_local(1 * time.millisecond)
			ticks <- 1
		}
	}

	fn netpoll_probe_timeout_reader(read_fd int, results chan string) {
		result := netpoll_wait(read_fd, .read, 20 * time.millisecond)
		results <- '${result}'
	}

	fn netpoll_probe_closer(read_fd int) {
		sleep_local(30 * time.millisecond)
		netpoll_close(read_fd)
	}

	fn netpoll_probe_write_waiter(fd int, results chan string) {
		result := netpoll_wait(fd, .write, 5 * time.second)
		results <- 'write:${result}'
	}

	// drive_local runs the local scheduler until `done` yields a value or the
	// deadline passes, returning the value.
	fn drive_local(done chan string) string {
		mut seen := ''
		deadline := time.sys_mono_now() + u64(2 * time.second)
		for time.sys_mono_now() < deadline {
			sleep_local(1 * time.millisecond)
			if done.len > 0 {
				seen = <-done
				break
			}
		}
		return seen
	}
}

fn test_netpoll_wakes_waiting_coroutine() {
	$if is_coroutine ? {
		read_fd, write_fd := netpoll_socket_pair()
		defer {
			os.fd_close(read_fd)
			os.fd_close(write_fd)
		}
		results := chan string{cap: 2}
		ticks := chan int{cap: 1000}
		go netpoll_probe_reader(read_fd, results)
		go netpoll_probe_writer(write_fd)
		go netpoll_probe_ticker(ticks)
		seen := drive_local(results)
		assert seen == 'read:ok'
		// The reader was parked on epoll while the ticker kept running.
		assert ticks.len >= 3
	}
}

fn test_netpoll_timeout_wakes_waiting_coroutine() {
	$if is_coroutine ? {
		read_fd, write_fd := netpoll_socket_pair()
		defer {
			os.fd_close(read_fd)
			os.fd_close(write_fd)
		}
		results := chan string{cap: 2}
		ticks := chan int{cap: 1000}
		go netpoll_probe_timeout_reader(read_fd, results)
		go netpoll_probe_ticker(ticks)
		seen := drive_local(results)
		assert seen == 'timeout'
		assert ticks.len >= 3
	}
}

fn test_netpoll_close_wakes_waiting_coroutine() {
	$if is_coroutine ? {
		read_fd, write_fd := netpoll_socket_pair()
		defer {
			os.fd_close(read_fd)
			os.fd_close(write_fd)
		}
		results := chan string{cap: 2}
		go netpoll_probe_reader(read_fd, results)
		go netpoll_probe_closer(read_fd)
		seen := drive_local(results)
		assert seen == 'wait:closed'
	}
}

fn test_netpoll_reader_and_writer_waiters_share_one_fd() {
	$if is_coroutine ? {
		read_fd, write_fd := netpoll_socket_pair()
		defer {
			os.fd_close(read_fd)
			os.fd_close(write_fd)
		}
		results := chan string{cap: 3}
		go netpoll_probe_reader(read_fd, results)
		go netpoll_probe_write_waiter(read_fd, results)
		go netpoll_probe_writer(write_fd)
		mut seen := []string{}
		for seen.len < 2 {
			value := drive_local(results)
			if value.len == 0 {
				break
			}
			seen << value
		}
		seen.sort()
		assert seen == ['read:ok', 'write:ready']
	}
}
