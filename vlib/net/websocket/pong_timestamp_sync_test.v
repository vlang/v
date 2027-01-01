// vtest build: !windows
module websocket

import sync
import time

struct PongSyncTransport {}

fn (mut t PongSyncTransport) read(mut buf []u8) !int {
	return 0
}

fn (mut t PongSyncTransport) write(buf []u8) !int {
	return buf.len
}

fn (mut t PongSyncTransport) close() ! {
}

// test_handle_ping_reads_last_pong_ut_safely checks that the ping task reads
// the last pong timestamp under the client state lock, matching Client.listen.
fn test_handle_ping_reads_last_pong_ut_safely() {
	now := time.now().unix()
	mut c := &Client{
		is_server:    true
		transport:    PongSyncTransport{}
		client_state: ClientState{ state: .open }
		last_pong_ut: now
	}
	mut s := new_server(.ip, 0, '')
	s.set_ping_interval(1)
	lock s.server_state {
		s.server_state.state = .open
		s.server_state.clients['pong-sync'] = &ServerClient{
			client: c
		}
	}
	mut wg := sync.new_waitgroup()
	wg.add(1)
	spawn fn [mut c, mut wg] () {
		defer {
			wg.done()
		}
		for _ in 0 .. 3000 {
			ts := time.now().unix()
			lock c.client_state {
				c.last_pong_ut = ts
			}
			time.sleep(500 * time.microsecond)
		}
	}()
	spawn s.handle_ping()
	time.sleep(2300 * time.millisecond)
	lock s.server_state {
		s.server_state.state = .closed
	}
	wg.wait()
}
