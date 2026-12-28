module coap

import net
import rand
import sync
import time

// Handler answers one CoAP request. Return a message with code_empty to send
// nothing (or an empty ACK for a confirmable request). Responses are
// piggybacked: the handler must not keep the request for a later reply.
pub type Handler = fn (request Message, addr net.Addr) Message

struct CachedReply {
	data    []u8
	expires time.Time
}

// serve_poll_interval is how long serve waits for a datagram before checking
// whether stop was called, so the server can idle and still be stoppable.
const serve_poll_interval = 100 * time.millisecond

// block1_state holds the blocks of an upload received so far.
struct Block1State {
mut:
	payload []u8
	next    u32
	szx     u8
}

// ObserveRegistration is one peer observing a resource.
pub struct ObserveRegistration {
pub mut:
	addr  net.Addr
	token []u8
	path  string
	seq   u32
mut:
	notification Message
	pending_id   u16
}

struct PendingNotification {
	key  string
	data []u8
mut:
	due     time.Time
	delay   time.Duration
	retries int
}

// ServerOptions configures block-wise limits and the response block size.
@[params]
pub struct ServerOptions {
pub mut:
	// max_block_payload caps a reassembled Block1 request body, in bytes.
	max_block_payload int = 1024 * 1024
	// block_size is the preferred Block2 response block size: 16..1024.
	block_size int = 1024
}

// Server is a CoAP server over one UDP socket.
pub struct Server {
pub:
	address string
mut:
	conn    &net.UdpConn = unsafe { nil }
	handler Handler      = nil
	mu      &sync.Mutex  = unsafe { nil }
	stopped bool
	next_id u16
	seen    map[string]CachedReply
	options ServerOptions
	// block1 reassembles uploads per peer and token.
	block1 map[string]Block1State
	// block2 caches full responses so follow-up block requests do not re-run
	// the handler (which may have side effects).
	block2 map[string]Message
	// observables are the paths that accept Observe registrations.
	observables map[string]bool
	// observers are the registered peers, keyed by peer address and token.
	observers map[string]ObserveRegistration
	// Keep at most the latest confirmable notification per registration.
	notify_ids map[u16]PendingNotification
}

// new_server binds address (`host:port`, port 0 for an ephemeral one) and
// returns a server that calls handler for every request.
pub fn new_server(address string, handler Handler, options ServerOptions) !&Server {
	conn := net.listen_udp(address)!
	return &Server{
		address:     address
		conn:        conn
		handler:     handler
		mu:          &sync.Mutex{}
		seen:        map[string]CachedReply{}
		options:     options
		block1:      map[string]Block1State{}
		block2:      map[string]Message{}
		observables: map[string]bool{}
		observers:   map[string]ObserveRegistration{}
		notify_ids:  map[u16]PendingNotification{}
	}
}

// local_addr returns the bound address, useful when the port was 0.
pub fn (s &Server) local_addr() !net.Addr {
	return s.conn.sock.address()
}

// serve handles requests until stop is called or the socket fails.
// It answers empty confirmable messages (CoAP pings) with a Reset.
// A handler reply that cannot be encoded yields a 5.00 response.
pub fn (mut s Server) serve() ! {
	mut buf := []u8{len: 65535}
	for {
		s.mu.lock()
		if !s.stopped && s.notify_ids.len > 0 {
			s.retry_notifications(time.now())
		}
		stopped := s.stopped
		s.mu.unlock()
		if stopped {
			return
		}
		s.conn.set_read_deadline(time.now().add(serve_poll_interval))
		n, addr := s.conn.read(mut buf) or {
			s.mu.lock()
			stopped_now := s.stopped
			s.mu.unlock()
			if err.code() == net.err_timed_out_code && !stopped_now {
				continue
			}
			if stopped_now {
				return
			}
			return err
		}
		if n == 0 {
			continue
		}
		request := decode(buf[..n]) or { continue }
		if request.msg_type in [.ack, .rst] {
			s.mu.lock()
			if pending := s.notify_ids[request.message_id] {
				key := pending.key
				if reg := s.observers[key] {
					if reg.addr.str() == addr.str() {
						if request.msg_type == .rst {
							s.remove_observer(key)
						}
						s.notify_ids.delete(request.message_id)
						if request.msg_type == .ack {
							s.observers[key].pending_id = 0
						}
					}
				}
			}
			s.mu.unlock()
			continue
		}
		if request.msg_type == .con && request.code == code_empty {
			reset := Message{
				msg_type:   .rst
				message_id: request.message_id
			}
			s.conn.write_to(addr, reset.encode()!)!
			continue
		}
		if !is_request(request.code) {
			continue
		}
		key := '${addr.str()}#${request.message_id}'
		if cached := s.seen[key] {
			// A retransmission gets the cached response again.
			if time.now() < cached.expires {
				if cached.data.len > 0 {
					s.conn.write_to(addr, cached.data)!
				}
				continue
			}
		}
		reply := s.process(request, addr)
		mut outgoing := reply
		outgoing.token = request.token
		if request.msg_type == .con {
			outgoing.msg_type = .ack
			outgoing.message_id = request.message_id
		} else {
			outgoing.msg_type = .non
			s.mu.lock()
			s.next_id = if s.next_id == 0xffff { u16(1) } else { s.next_id + 1 }
			message_id := s.next_id
			s.mu.unlock()
			outgoing.message_id = message_id
		}
		mut encoded := []u8{}
		if outgoing.code != code_empty {
			encoded = outgoing.encode() or {
				if request.option(opt_observe) != none && outgoing.option(opt_observe) != none {
					s.mu.lock()
					s.remove_observer('${addr.str()}#${request.token.bytestr()}')
					s.mu.unlock()
				}
				s.block2.delete('${addr.str()}#${request.token.hex()}#${request.code}#${request.uri_path()}')
				fallback := Message{
					msg_type:   outgoing.msg_type
					message_id: outgoing.message_id
					token:      request.token
					code:       code_internal_server_error
				}
				fallback.encode()!
			}
		} else if request.msg_type == .con {
			ack := Message{
				msg_type:   .ack
				message_id: request.message_id
			}
			encoded = ack.encode()!
		}
		if encoded.len > 0 {
			s.conn.write_to(addr, encoded)!
		}
		s.cache_reply(key, encoded)
	}
}

fn (mut s Server) cache_reply(key string, encoded []u8) {
	// Maps iterate in insertion order. Reinsert expired keys at the back.
	s.seen.delete(key)
	if s.seen.len >= 1024 {
		for oldest, _ in s.seen {
			s.seen.delete(oldest)
			break
		}
	}
	// Default EXCHANGE_LIFETIME from RFC 7252 section 4.8.2.
	s.seen[key] = CachedReply{
		data:    encoded
		expires: time.now().add(247 * time.second)
	}
}

// Called with s.mu held.
fn (mut s Server) remove_observer(key string) {
	if reg := s.observers[key] {
		s.notify_ids.delete(reg.pending_id)
		s.observers.delete(key)
	}
}

// The serve loop polls even on an idle socket. Newer values supersede older ones.
fn (mut s Server) retry_notifications(now time.Time) {
	for _, mut pending in s.notify_ids {
		if now < pending.due { continue }
		if pending.retries >= 4 {
			s.remove_observer(pending.key)
			continue
		}
		reg := s.observers[pending.key] or { continue }
		pending.retries++
		pending.delay *= 2
		pending.due = now.add(pending.delay)
		s.conn.write_to(reg.addr, pending.data) or { continue }
	}
}

// process applies Observe to the final response, including block-wise errors.
fn (mut s Server) process(req Message, addr net.Addr) Message {
	// Cancel immediately, but wait for the final response before registering.
	mut register := false
	if opt := req.option(opt_observe) {
		value := option_uint(opt)
		register = value == 0 && req.code == code_get
		if value == 1 {
			s.mu.lock()
			s.remove_observer('${addr.str()}#${req.token.bytestr()}')
			s.mu.unlock()
		}
	}
	mut out := s.process_blocks(req, addr)
	// A Block1 Continue is an intermediate response, not a completed registration.
	if register && out.code != code_continue {
		path := req.uri_path()
		key := '${addr.str()}#${req.token.bytestr()}'
		s.mu.lock()
		if code_class(out.code) == 2 && s.observables[path] {
			mut reg := s.observers[key] or {
				ObserveRegistration{
					addr:  addr
					token: req.token.clone()
				}
			}
			// A refresh supersedes both the old representation and its retry timer.
			s.notify_ids.delete(reg.pending_id)
			reg.pending_id = 0
			reg.notification = Message{}
			reg.path = path
			s.observers[key] = reg
			out.set_option(uint_option(opt_observe, reg.seq))
		} else {
			out.remove_option(opt_observe)
			if code_class(out.code) != 2 && s.observers[key].path == path {
				s.remove_observer(key)
			}
		}
		s.mu.unlock()
	}
	return out
}

// process_blocks handles Block1 reassembly, the handler and Block2 slicing.
fn (mut s Server) process_blocks(request Message, addr net.Addr) Message {
	mut req := request
	req_block2 := req.block(opt_block2)
	if b := req_block2 {
		if !b.is_valid() || b.more {
			return response(code_bad_option, []u8{}, none)
		}
	}
	// Block1: reassemble an uploaded body.
	if b1 := req.block(opt_block1) {
		if !b1.is_valid() || !valid_block_payload(b1, req.payload.len) {
			return response(code_bad_option, []u8{}, none)
		}
		key := '${addr.str()}#${req.token.bytestr()}'
		if b1.num == 0 {
			if req.payload.len > s.options.max_block_payload {
				s.block1.delete(key)
				return response(code_request_entity_too_large, []u8{}, none)
			}
			if s.block1.len > 64 {
				s.block1.clear()
			}
			s.block1[key] = Block1State{
				payload: req.payload.clone()
				next:    1
				szx:     b1.szx
			}
		} else {
			mut state := s.block1[key] or {
				return response(code_request_entity_incomplete, []u8{}, none)
			}
			if b1.num != state.next || b1.szx != state.szx {
				return response(code_request_entity_incomplete, []u8{}, none)
			}
			if state.payload.len + req.payload.len > s.options.max_block_payload {
				s.block1.delete(key)
				return response(code_request_entity_too_large, []u8{}, none)
			}
			state.payload << req.payload
			state.next++
			s.block1[key] = state
		}
		if b1.more {
			mut reply := response(code_continue, []u8{}, none)
			reply.set_option(b1.option(opt_block1))
			return reply
		}
		state := s.block1[key] or { Block1State{} }
		req.payload = state.payload
		s.block1.delete(key)
		req.remove_option(opt_block1)
	}
	// Block2: a follow-up block request is served from the cached response,
	// so a handler with side effects runs once per transfer.
	cache_key := '${addr.str()}#${req.token.hex()}#${req.code}#${req.uri_path()}'
	mut reply := Message{}
	mut from_cache := false
	if b := req_block2 {
		if b.num > 0 {
			if req.code == code_get {
				s.mu.lock()
				if reg := s.observers['${addr.str()}#${req.token.bytestr()}'] {
					if reg.path == req.uri_path() && reg.notification.code == code_content {
						reply = reg.notification
						from_cache = true
					}
				}
				s.mu.unlock()
			}
			if !from_cache {
				if cached := s.block2[cache_key] {
					reply = cached
					from_cache = true
				} else if req.code != code_get {
					// A follow-up has no original body. Never replay a write on cache eviction.
					return response(code_bad_option, []u8{}, none)
				}
			}
		}
	}
	if !from_cache {
		s.block2.delete(cache_key)
		reply = s.handler(req, addr)
	}
	mut out := reply
	if is_response(out.code) && code_class(out.code) == 2 {
		mut szx := block_szx(s.options.block_size)
		mut num := u32(0)
		mut requested := false
		if b := req_block2 {
			szx = b.szx
			num = b.num
			requested = true
		}
		size := 16 << szx
		if requested || out.payload.len > size {
			if num == 0 {
				s.block2[cache_key] = out
				if s.block2.len > 64 {
					s.block2.clear()
					s.block2[cache_key] = out
				}
			}
			offset := int(num) * size
			if offset > 0 && offset >= out.payload.len {
				return response(code_bad_option, []u8{}, none)
			}
			end := if offset + size < out.payload.len { offset + size } else { out.payload.len }
			out.payload = out.payload[offset..end]
			out.set_option(Block{
				num:  num
				more: end < reply.payload.len
				szx:  szx
			}.option(opt_block2))
			out.set_option(uint_option(opt_size2, u32(reply.payload.len)))
		}
	}
	// Acknowledge the completed upload only on this response, outside the Block2 cache.
	if last := request.block(opt_block1) {
		out.set_option(last.option(opt_block1))
	}
	return out
}

// stop ends serve and closes the socket. It is safe to call from another
// thread.
pub fn (mut s Server) stop() {
	s.mu.lock()
	s.stopped = true
	s.mu.unlock()
	s.conn.close() or {}
}

// set_observable allows successful GET requests carrying Observe=0 to
// register their peer for notifications on path.
pub fn (mut s Server) set_observable(path string) {
	s.mu.lock()
	s.observables[path] = true
	s.mu.unlock()
}

// unset_observable stops new registrations for path. Existing observers stay
// registered until they cancel or reset the observation.
pub fn (mut s Server) unset_observable(path string) {
	s.mu.lock()
	s.observables.delete(path)
	s.mu.unlock()
}

// observer_count returns the number of peers observing path.
pub fn (mut s Server) observer_count(path string) int {
	s.mu.lock()
	defer {
		s.mu.unlock()
	}
	mut count := 0
	for _, reg in s.observers {
		if reg.path == path {
			count++
		}
	}
	return count
}

// notify sends a CON notification with the next Observe sequence number to
// every peer observing path, and returns the number of peers notified.
// The latest notification is retried up to four times. Large values use Block2.
pub fn (mut s Server) notify(path string, payload []u8, content_format ?u16) !int {
	s.mu.lock()
	defer {
		s.mu.unlock()
	}
	mut keys := []string{}
	for key, reg in s.observers {
		if reg.path == path {
			keys << key
		}
	}
	mut sent := 0
	for key in keys {
		mut reg := s.observers[key] or { continue }
		reg.seq = (reg.seq + 1) & 0xffffff
		if s.notify_ids.len >= 65535 {
			return error('no free notification message ID')
		}
		s.next_id = if s.next_id == 0xffff { u16(1) } else { s.next_id + 1 }
		for s.next_id in s.notify_ids {
			s.next_id = if s.next_id == 0xffff { u16(1) } else { s.next_id + 1 }
		}
		mut msg := Message{
			msg_type:   MessageType.con
			code:       code_content
			message_id: s.next_id
			token:      reg.token
			options:    [uint_option(opt_observe, reg.seq)]
			payload:    payload
		}
		if cf := content_format {
			msg.set_option(uint_option(opt_content_format, u32(cf)))
		}
		szx := block_szx(s.options.block_size)
		size := 16 << szx
		reg.notification = Message{}
		if payload.len > size {
			msg.set_option(uint_option(opt_etag, reg.seq))
			reg.notification = Message{ ...msg, options: msg.options.clone(), payload: payload.clone() }
			reg.notification.remove_option(opt_observe)
			msg.payload = payload[..size]
			msg.set_option(Block{ more: true, szx: szx }.option(opt_block2))
		}
		encoded := msg.encode()!
		s.conn.write_to(reg.addr, encoded)!
		s.notify_ids.delete(reg.pending_id)
		reg.pending_id = msg.message_id
		s.observers[key] = reg
		delay := time.Duration(2000 + rand.intn(1001) or { 0 }) * time.millisecond
		s.notify_ids[msg.message_id] = PendingNotification{
			key:   key
			data:  encoded
			delay: delay
			due:   time.now().add(delay)
		}
		sent++
	}
	return sent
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
