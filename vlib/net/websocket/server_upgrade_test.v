module websocket

import log
import time

struct UpgradeTransport {
	pings chan bool = chan bool{cap: 8}
}

fn (mut t UpgradeTransport) read(mut buf []u8) !int {
	// Empty masked close frame ends the upgraded connection.
	frame := [u8(0x88), 0x80, 1, 2, 3, 4]
	return copy(mut buf, frame)
}

fn (mut t UpgradeTransport) write(buf []u8) !int {
	if buf[0] == 0x89 {
		t.pings <- true
	}
	return buf.len
}

fn (mut t UpgradeTransport) close() ! {}

fn test_upgraded_connection_inherits_logger() ! {
	mut logger := &log.Log{}
	logger.set_level(.error)
	mut server := new_server(.ip, 0, '', logger: logger)
	accepted := server.handle_transport_handshake(&UpgradeTransport{}, false, 'key')!
	assert accepted.client.logger.get_level() == .error
}

fn test_upgraded_connection_has_no_invented_resource_name() ! {
	mut server := new_server(.ip, 0, '')
	accepted := server.handle_transport_handshake(&UpgradeTransport{}, false, 'key')!
	assert accepted.resource_name == ''
}

fn test_upgrades_share_one_server_ping_loop() ! {
	mut server := new_server(.ip, 0, '')
	server.set_ping_interval(1)
	server.set_state(.open)
	defer { server.set_state(.closed) }
	// A client already on the server should receive only one ping per interval.
	transport := &UpgradeTransport{}
	client := &Client{
		transport:    ServerTransport(transport)
		is_server:    true
		client_state: ClientState{ state: .open }
		last_pong_ut: time.now().unix()
	}
	lock server.server_state {
		server.server_state.clients['existing'] = &ServerClient{ client: client }
	}
	for _ in 0 .. 2 {
		server.handle_transport_handshake(&UpgradeTransport{}, false, 'key')!
	}
	select {
		_ := <-transport.pings {
		}
		3 * time.second {
			return error('missing server ping')
		}
	}
	select {
		_ := <-transport.pings {
			return error('duplicate server ping')
		}
		200 * time.millisecond {
		}
	}
}
