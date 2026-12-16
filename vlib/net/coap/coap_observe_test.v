module coap

import net
import time

fn observe_handler(request Message, _addr net.Addr) Message {
	match request.uri_path() {
		'/temp' {
			return response(code_content, '21.5'.bytes(), ?u16(format_text_plain))
		}
		else {
			return response(code_not_found, []u8{}, none)
		}
	}
}

fn serve_observe(mut server Server) {
	server.serve() or {}
}

struct Notification {
	seq     u32
	payload string
}

struct ObserveServer {
mut:
	server &Server = unsafe { nil }
	port   int
}

fn start_observe_server() !ObserveServer {
	mut server := new_server('127.0.0.1:0', observe_handler, ServerOptions{})!
	server.set_observable('/temp')
	port := server.local_addr()!.str().all_after_last(':').int()
	spawn serve_observe(mut server)
	return ObserveServer{
		server: server
		port:   port
	}
}

fn test_observe_notifications_and_cancel() ! {
	mut ts := start_observe_server()!
	mut client := new_client('127.0.0.1:${ts.port}', ClientOptions{
		timeout: time.second
	})!
	defer {
		client.close() or {}
		ts.server.stop()
	}
	notifications := chan Notification{cap: 8}
	mut handle := client.observe('/temp', fn [notifications] (msg Message) {
		seq := msg.option(opt_observe) or { Option{} }
		notifications <- Notification{
			seq:     option_uint(seq)
			payload: msg.payload.bytestr()
		}
	})!
	assert ts.server.observer_count('/temp') == 1
	assert ts.server.notify('/temp', '22.0'.bytes(), ?u16(format_text_plain))! == 1
	assert ts.server.notify('/temp', '23.0'.bytes(), ?u16(format_text_plain))! == 1
	first := <-notifications
	second := <-notifications
	assert first.payload == '22.0'
	assert second.payload == '23.0'
	assert second.seq > first.seq
	large := 'x'.repeat(2048)
	assert ts.server.notify('/temp', large.bytes(), none)! == 1
	select {
		third := <-notifications {
			assert third.payload == large
		}
		2 * time.second {
			assert false, 'missing notification'
		}
	}
	handle.cancel()!
	assert ts.server.observer_count('/temp') == 0
	assert ts.server.notify('/temp', '24.0'.bytes(), none)! == 0
	select {
		late := <-notifications {
			_ = late
			assert false
		}
		200 * time.millisecond {
			assert true
		}
	}
}

fn test_observe_requires_observable_resource() ! {
	mut ts := start_observe_server()!
	mut client := new_client('127.0.0.1:${ts.port}', ClientOptions{
		timeout: time.second
	})!
	defer {
		client.close() or {}
		ts.server.stop()
	}
	if _ := client.observe('/missing', fn (msg Message) {
		_ = msg
	}) {
		assert false
	} else {
		assert err.msg() == err_no_observe.msg()
	}
}
