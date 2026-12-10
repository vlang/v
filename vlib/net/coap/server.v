module coap

import net
import sync

// Handler answers one CoAP request. Return a message with code_empty to send
// nothing (or an empty ACK for a confirmable request). Responses are
// piggybacked: the handler must not keep the request for a later reply.
pub type Handler = fn (request Message, addr net.Addr) Message

// Server is a CoAP server over one UDP socket.
pub struct Server {
pub:
	address string
mut:
	conn    &net.UdpConn = unsafe { nil }
	handler Handler      = unsafe { nil }
	mu      &sync.Mutex  = unsafe { nil }
	stopped bool
	next_id u16
	seen    map[string][]u8
}

// new_server binds address (`host:port`, port 0 for an ephemeral one) and
// returns a server that calls handler for every request.
pub fn new_server(address string, handler Handler) !&Server {
	conn := net.listen_udp(address)!
	return &Server{
		address: address
		conn:    conn
		handler: handler
		mu:      &sync.Mutex{}
		seen:    map[string][]u8{}
	}
}

// local_addr returns the bound address, useful when the port was 0.
pub fn (s &Server) local_addr() !net.Addr {
	return s.conn.sock.address()
}

// serve handles requests until stop is called or the socket fails.
pub fn (mut s Server) serve() ! {
	mut buf := []u8{len: 1500}
	for {
		s.mu.lock()
		stopped := s.stopped
		s.mu.unlock()
		if stopped {
			return
		}
		n, addr := s.conn.read(mut buf) or {
			s.mu.lock()
			stopped_now := s.stopped
			s.mu.unlock()
			if stopped_now {
				return
			}
			return err
		}
		if n == 0 {
			continue
		}
		request := decode(buf[..n]) or { continue }
		if request.msg_type == .ack || request.msg_type == .rst {
			continue
		}
		key := '${addr.str()}#${request.message_id}'
		if cached := s.seen[key] {
			// A retransmission gets the cached response again.
			s.conn.write_to(addr, cached)!
			continue
		}
		reply := s.handler(request, addr)
		mut outgoing := reply
		outgoing.token = request.token
		if request.msg_type == .con {
			outgoing.msg_type = .ack
			outgoing.message_id = request.message_id
		} else {
			outgoing.msg_type = .non
			s.next_id = if s.next_id == 0xffff { u16(1) } else { s.next_id + 1 }
			outgoing.message_id = s.next_id
		}
		if outgoing.code != code_empty {
			encoded := outgoing.encode()!
			s.conn.write_to(addr, encoded)!
			if s.seen.len > 1024 {
				s.seen.clear()
			}
			s.seen[key] = encoded
		} else if request.msg_type == .con {
			ack := Message{
				msg_type:   MessageType.ack
				code:       code_empty
				message_id: request.message_id
			}
			s.conn.write_to(addr, ack.encode()!)!
		}
	}
}

// stop ends serve and closes the socket. It is safe to call from another
// thread.
pub fn (mut s Server) stop() {
	s.mu.lock()
	s.stopped = true
	s.mu.unlock()
	s.conn.close() or {}
}

// response builds a reply message with an optional Content-Format option.
pub fn response(code u8, payload []u8, content_format ?u16) Message {
	mut msg := Message{
		code:    code
		payload: payload
	}
	if cf := content_format {
		msg.options << uint_option(opt_content_format, u32(cf))
	}
	return msg
}
