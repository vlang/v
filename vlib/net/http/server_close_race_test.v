module http

import net
import time

struct CloseRaceHandler {}

fn (mut h CloseRaceHandler) handle(_ Request) Response {
	return Response{
		status_code: 200
		body:        'ok'
	}
}

// test_close_does_not_race_with_accept_loop checks that closing the listener
// and clearing its socket handle does not race with the accept loop reading it.
fn test_close_does_not_race_with_accept_loop() {
	mut handler := CloseRaceHandler{}
	for _ in 0 .. 6 {
		listener := net.listen_tcp(.ip, '127.0.0.1:0')!
		mut server := &Server{
			handler:              handler
			accept_timeout:       10 * time.millisecond
			listener:             listener
			show_startup_message: false
		}
		spawn server.listen_and_serve()
		time.sleep(25 * time.millisecond)
		server.close()
		assert server.listener.sock.handle == -1
	}
}
