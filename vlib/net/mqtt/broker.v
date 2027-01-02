// MQTT broker: an in-memory message router for MQTT 3.1.1 and 5.0 clients.
//
// The broker keeps subscriptions, retained messages and in-flight QoS state
// in memory. Every connection has one reader thread (the one that runs the
// packet loop) and one writer thread that drains an outbox channel, so only
// a single thread ever writes to a socket. All broker-wide state is guarded
// by one mutex.
module mqtt

import net
import sync
import time

// err_client_id is returned when an MQTT 3.1.1 client connects without a
// client id and without asking for a clean session.
const err_client_id = error('mqtt: broker requires a client id for a persistent session')

// err_broker_full is returned when max_clients is reached.
const err_broker_full = error('mqtt: broker is full')

// BrokerOptions configures a Broker.
@[params]
pub struct BrokerOptions {
pub mut:
	// address is the TCP address to listen on. Port 0 binds an ephemeral
	// port, which port reports.
	address string = '0.0.0.0:1883'
	// max_clients caps the number of simultaneously connected clients.
	max_clients int = 256
	// max_queued caps the packets buffered for one slow client.
	max_queued int = 1024
}

// ConnHandle owns a connection. Any thread can interrupt it, but only the
// reader thread closes it, when no thread uses the socket anymore: closing it
// earlier would let the reader or the writer continue on a new connection
// that got the same file descriptor.
@[heap]
struct ConnHandle {
mut:
	mu       &sync.Mutex = unsafe { nil } // guards closed
	write_mu &sync.Mutex = unsafe { nil } // held during a write, taken before mu
	conn     &net.TcpConn
	closed   bool
}

// new_conn_handle wraps conn in a close-once handle.
fn new_conn_handle(conn &net.TcpConn) &ConnHandle {
	return &ConnHandle{
		mu:       &sync.Mutex{}
		write_mu: &sync.Mutex{}
		conn:     conn
	}
}

// interrupt ends the connection for both sides, which wakes a blocked read or
// write. The reader thread then closes the socket.
fn (mut h ConnHandle) interrupt() {
	h.mu.lock()
	defer { h.mu.unlock() }
	if !h.closed {
		net.shutdown(h.conn.sock.handle)
	}
}

// close closes the socket. Only the reader thread calls it, after its last read.
fn (mut h ConnHandle) close() {
	h.interrupt()
	h.write_mu.lock()
	defer { h.write_mu.unlock() }
	h.mu.lock()
	defer { h.mu.unlock() }
	if h.closed {
		return
	}
	h.closed = true
	h.conn.close() or {}
}

// write sends all of data, unless the connection is closed.
fn (mut h ConnHandle) write(data []u8) ! {
	h.write_mu.lock()
	defer { h.write_mu.unlock() }
	if h.closed {
		return err_closed
	}
	write_all(mut h.conn, data)!
}

// ClientSession is the broker state for one connected client.
struct ClientSession {
mut:
	guard         &ConnHandle
	outbox        chan []u8
	version       ProtocolVersion
	client_id     string
	keep_alive    time.Duration
	will          ?Will
	generation    int
	subscriptions map[string]Subscription
	outgoing      map[u16]Publish
	incoming      map[u16]Publish
	next_id       u16
	last_seen     u64 // monotonic, so clock changes do not expire clients
	closed        bool
}

// RouteTarget is one subscriber that matched a published topic.
struct RouteTarget {
	generation int
	retain     bool
	client_id  string
	qos        QoS
}

// RetainedDelivery is a retained message queued for a new subscription.
struct RetainedDelivery {
	client_id string
	message   Publish
	qos       QoS
}

// Broker is an in-memory MQTT broker.
pub struct Broker {
pub mut:
	options BrokerOptions
mut:
	listener     &net.TcpListener = unsafe { nil }
	mu           &sync.Mutex      = unsafe { nil }
	clients      map[string]&ClientSession
	retained_map map[string]Publish
	housekeeper  chan bool
	stopped      bool
	bound_port   int
	generations  int
	anonymous    int
}

// new_broker binds the listening socket and returns a Broker. Call serve to
// accept connections.
pub fn new_broker(options BrokerOptions) !&Broker {
	listener := net.listen_tcp(.ip, options.address)!
	port := listener.addr()!.str().all_after_last(':').int()
	return &Broker{
		options:      options
		listener:     listener
		mu:           &sync.Mutex{}
		clients:      map[string]&ClientSession{}
		retained_map: map[string]Publish{}
		housekeeper:  chan bool{cap: 1}
		bound_port:   port
	}
}

// port returns the TCP port the broker is bound to. It is useful after
// binding an ephemeral address such as `127.0.0.1:0`.
pub fn (b &Broker) port() int {
	return b.bound_port
}

fn accept_backoff(previous time.Duration) time.Duration {
	if previous == 0 { return 5 * time.millisecond }
	if previous >= 100 * time.millisecond { return 200 * time.millisecond }
	return 2 * previous
}

// serve accepts connections until stop is called, backing off on repeated accept errors.
pub fn (mut b Broker) serve() ! {
	if isnil(b.listener) {
		return error('mqtt: broker has no listener')
	}
	// A timeout lets the accept loop notice stop even where closing the
	// socket does not wake a blocked accept.
	b.listener.set_accept_timeout(200 * time.millisecond)
	spawn broker_housekeeping(mut b)
	mut delay := time.Duration(0)
	for {
		if b.is_stopped() {
			break
		}
		mut conn := b.listener.accept() or {
			if b.is_stopped() {
				break
			}
			if err.code() == net.err_timed_out_code {
				delay = 0
			} else {
				delay = accept_backoff(delay)
				time.sleep(delay)
			}
			continue
		}
		delay = 0
		spawn handle_connection(mut b, mut conn)
	}
}

// stop closes the listener and every client connection; serve returns after
// it is called.
pub fn (mut b Broker) stop() {
	b.mu.lock()
	if b.stopped {
		b.mu.unlock()
		return
	}
	b.stopped = true
	mut guards := []&ConnHandle{}
	mut outboxes := []chan []u8{}
	for _, s in b.clients {
		guards << s.guard
		outboxes << s.outbox
	}
	b.mu.unlock()
	b.housekeeper.try_push(true)
	b.listener.close() or {}
	for i in 0 .. guards.len {
		mut guard := guards[i]
		guard.interrupt()
	}
	for i in 0 .. outboxes.len {
		outboxes[i].close()
	}
}

// retained returns the retained message for a topic, for inspection.
pub fn (mut b Broker) retained(topic string) ?Publish {
	b.mu.lock()
	defer { b.mu.unlock() }
	if p := b.retained_map[topic] {
		return p
	}
	return none
}

// is_stopped reports whether stop was called.
fn (mut b Broker) is_stopped() bool {
	b.mu.lock()
	defer { b.mu.unlock() }
	return b.stopped
}

// broker_housekeeping enforces keep-alive timeouts until the broker stops.
fn broker_housekeeping(mut b Broker) {
	for {
		select {
			stop := <-b.housekeeper {
				if stop {
					return
				}
			}
			200 * time.millisecond {
				b.expire_clients()
			}
		}
	}
}

// expire_clients closes connections that went silent for longer than one and
// a half keep-alive periods. The reader thread wakes with an error and does
// the session cleanup (including the will).
fn (mut b Broker) expire_clients() {
	mut expired := []&ConnHandle{}
	b.mu.lock()
	now := time.sys_mono_now()
	for id in b.clients.keys() {
		mut s := b.clients[id] or { continue }
		if s.closed || s.keep_alive <= 0 {
			continue
		}
		if now - s.last_seen > u64(s.keep_alive * 3 / 2) {
			s.closed = true
			expired << s.guard
		}
	}
	b.mu.unlock()
	for i in 0 .. expired.len {
		mut guard := expired[i]
		guard.interrupt()
	}
}

// open_session registers a new client. A second connection with the same
// client id replaces the first, as the specification requires.
fn (mut b Broker) open_session(guard &ConnHandle, options ConnectOptions) !&ClientSession {
	mut replaced := []&ClientSession{}
	mut client_id := options.client_id
	b.mu.lock()
	if b.stopped {
		b.mu.unlock()
		return error('mqtt: broker is stopped')
	}
	if client_id == '' {
		if options.version == .v3_1_1 && !options.clean_start {
			b.mu.unlock()
			return err_client_id
		}
		for {
			b.anonymous++
			client_id = 'v-broker-${b.anonymous}'
			if client_id !in b.clients {
				break
			}
		}
	}
	if b.clients.len >= b.options.max_clients && client_id !in b.clients {
		b.mu.unlock()
		return err_broker_full
	}
	if client_id in b.clients {
		mut existing := b.clients[client_id] or { nil }
		if !isnil(existing) {
			existing.closed = true
			b.clients.delete(client_id)
			replaced << existing
		}
	}
	b.generations++
	queue_cap := if b.options.max_queued > 0 { b.options.max_queued } else { 1 }
	session := &ClientSession{
		guard:         guard
		outbox:        chan []u8{cap: queue_cap}
		version:       options.version
		client_id:     client_id
		keep_alive:    options.keep_alive
		will:          options.will
		generation:    b.generations
		subscriptions: map[string]Subscription{}
		outgoing:      map[u16]Publish{}
		incoming:      map[u16]Publish{}
		last_seen:     time.sys_mono_now()
	}
	b.clients[client_id] = session
	b.mu.unlock()
	for i in 0 .. replaced.len {
		mut old := replaced[i]
		mut old_guard := old.guard
		old_guard.interrupt()
		old.outbox.close()
		if w := old.will {
			b.publish_will(client_id, w)
		}
	}
	return session
}

// close_session removes a session and publishes its will unless the client
// disconnected cleanly. Only the current generation is removed, so a
// superseded connection cannot tear down its replacement.
fn (mut b Broker) close_session(client_id string, generation int, clean bool) {
	mut will := ?Will(none)
	b.mu.lock()
	mut s := b.clients[client_id] or {
		b.mu.unlock()
		return
	}
	if s.generation != generation {
		b.mu.unlock()
		return
	}
	b.clients.delete(client_id)
	if !clean {
		will = s.will
	}
	s.closed = true
	s.outbox.close()
	b.mu.unlock()
	if w := will {
		b.publish_will(client_id, w)
	}
}

// publish_will routes a will message as if its owner had published it.
fn (mut b Broker) publish_will(client_id string, w Will) {
	b.accept_message(client_id, Publish{
		topic:   w.topic
		payload: w.payload
		qos:     w.qos
		retain:  w.retain
	})
}

// touch records activity on a session, for the keep-alive check.
fn (mut b Broker) touch(client_id string, generation int) {
	b.mu.lock()
	defer { b.mu.unlock() }
	mut s := b.clients[client_id] or { return }
	if s.generation == generation {
		s.last_seen = time.sys_mono_now()
	}
}

// send_packet encodes p for the session's protocol version and queues it.
fn (mut b Broker) send_packet(client_id string, generation int, p Packet) {
	b.mu.lock()
	defer { b.mu.unlock() }
	mut s := b.clients[client_id] or { return }
	if s.closed || s.generation != generation {
		return
	}
	data := p.encode(s.version) or { return }
	s.outbox.try_push(data)
}

// force_close closes a session's connection after a protocol violation.
fn (mut b Broker) force_close(client_id string, generation int) {
	b.mu.lock()
	defer { b.mu.unlock() }
	mut s := b.clients[client_id] or { return }
	if s.generation != generation {
		return
	}
	s.closed = true
	mut guard := s.guard
	guard.interrupt()
}

// accept_message stores a retained message and routes it to subscribers.
fn (mut b Broker) accept_message(client_id string, p Publish) {
	if p.retain {
		b.mu.lock()
		if p.payload.len == 0 {
			b.retained_map.delete(p.topic)
		} else {
			b.retained_map[p.topic] = Publish{
				topic:   p.topic
				payload: p.payload.clone()
				qos:     p.qos
			}
		}
		b.mu.unlock()
	}
	b.route_message(client_id, p)
}

// route_message delivers p to every matching subscription, once per client,
// at the highest granted QoS capped by the message QoS.
fn (mut b Broker) route_message(publisher string, p Publish) {
	mut targets := []RouteTarget{}
	b.mu.lock()
	for id in b.clients.keys() {
		s := b.clients[id] or { continue }
		if s.closed {
			continue
		}
		mut granted := QoS.at_most_once
		mut matched := false
		mut retain := false
		for filter, sub in s.subscriptions {
			if sub.no_local && id == publisher {
				continue
			}
			if filter_matches(filter, p.topic) {
				matched = true
				retain = retain || (p.retain && sub.retain_as_published)
				qos := sub.qos
				if int(qos) > int(granted) {
					granted = qos
				}
			}
		}
		if matched {
			targets << RouteTarget{
				generation: s.generation
				retain:     retain
				client_id:  id
				qos:        lower_qos(p.qos, granted)
			}
		}
	}
	b.mu.unlock()
	for t in targets {
		b.deliver_to(t.client_id, t.generation, p, t.qos, t.retain)
	}
}

// deliver_to queues one message for one subscriber, setting up the broker's
// side of the QoS 1 or 2 handshake.
fn (mut b Broker) deliver_to(client_id string, generation int, p Publish, qos QoS, retain bool) {
	b.mu.lock()
	defer { b.mu.unlock() }
	mut s := b.clients[client_id] or { return }
	if s.closed || s.generation != generation {
		return
	}
	mut msg := Publish{
		topic:   p.topic
		payload: p.payload
		qos:     qos
		retain:  retain
	}
	if qos == .at_most_once {
		data := Packet(msg).encode(s.version) or { return }
		s.outbox.try_push(data)
		return
	}
	id := s.allocate_id()
	if id == 0 {
		return
	}
	msg.packet_id = id
	s.outgoing[id] = msg
	data := Packet(msg).encode(s.version) or {
		s.outgoing.delete(id)
		return
	}
	if s.outbox.try_push(data) != .success {
		s.outgoing.delete(id)
	}
}

// allocate_id returns a free packet identifier, or 0 when all are in use.
fn (mut s ClientSession) allocate_id() u16 {
	for _ in 0 .. 65535 {
		s.next_id++
		if s.next_id == 0 {
			s.next_id = 1
		}
		if s.next_id !in s.outgoing {
			return s.next_id
		}
	}
	return 0
}

// handle_connection runs one client connection: the CONNECT handshake, then
// the reader loop. It owns the reader side; a writer thread owns the socket
// writes.
fn handle_connection(mut b Broker, mut conn net.TcpConn) {
	mut guard := new_conn_handle(conn)
	defer {
		guard.close()
	}
	// The protocol version is only known after reading CONNECT, so the first
	// frame is decoded by hand.
	first := read_frame(mut conn) or { return }
	level := connect_level(first) or { return }
	version := match level {
		4 { ProtocolVersion.v3_1_1 }
		5 { ProtocolVersion.v5_0 }
		else {
			// Unsupported protocol level: a 3.1.1-shaped CONNACK with
			// "unacceptable protocol version", then close.
			write_all(mut conn, [u8(0x20), 0x02, 0x00, 0x01]) or {}
			return
		}
	}
	packet := decode_with_version(first, version) or { return }
	options := match packet {
		Connect { packet.options }
		else { return }
	}
	if w := options.will {
		if !valid_topic_name(w.topic) {
			return
		}
	}
	session := b.open_session(guard, options) or {
		code := connect_error_code(err, version)
		write_connack(mut conn, version, code, false, []) or {}
		return
	}
	client_id := session.client_id
	generation := session.generation
	outbox := session.outbox
	mut connack_props := []Property{}
	if options.client_id == '' && version == .v5_0 {
		connack_props << Property{
			id:    .assigned_client_id
			value: PropertyValue(client_id)
		}
	}
	write_connack(mut conn, version, 0, false, connack_props) or {
		b.close_session(client_id, generation, false)
		return
	}
	// From here on, expire_clients closes the connection of a silent client.
	conn.set_read_timeout(net.infinite_timeout)
	spawn broker_writer(mut guard, outbox)
	mut clean := false
	for {
		if b.is_stopped() {
			break
		}
		p := read_packet_from(mut conn, version) or { break }
		b.touch(client_id, generation)
		match p {
			Connect {
				// A second CONNECT is a protocol violation.
				break
			}
			Publish {
				b.handle_publish(client_id, generation, p)
			}
			PubAck {
				b.handle_puback(client_id, generation, p)
			}
			PubRec {
				b.handle_pubrec(client_id, generation, p)
			}
			PubRel {
				b.handle_pubrel(client_id, generation, p)
			}
			PubComp {
				b.handle_pubcomp(client_id, generation, p)
			}
			Subscribe {
				b.handle_subscribe(client_id, generation, p)
			}
			Unsubscribe {
				b.handle_unsubscribe(client_id, generation, p)
			}
			PingReq {
				b.send_packet(client_id, generation, Packet(PingResp{}))
			}
			Disconnect {
				// MQTT 5 reason 0x04 asks for the will to be sent anyway.
				clean = p.reason_code != 4
				break
			}
			else {
				break
			}
		}
	}
	b.close_session(client_id, generation, clean)
}

// broker_writer drains one client's outbox. It is the only thread that writes
// to that client's socket.
fn broker_writer(mut guard ConnHandle, outbox chan []u8) {
	for {
		data := <-outbox or { break }
		if data.len == 0 {
			break
		}
		guard.write(data) or {
			// Wake the reader, which is blocked on the same connection.
			guard.interrupt()
			break
		}
	}
}

// handle_publish processes an application message from a client, including
// the publisher's side of the QoS handshakes.
fn (mut b Broker) handle_publish(client_id string, generation int, p Publish) {
	if !valid_topic_name(p.topic) {
		b.force_close(client_id, generation)
		return
	}
	match p.qos {
		.at_most_once {
			b.accept_message(client_id, p)
		}
		.at_least_once {
			b.accept_message(client_id, p)
			b.send_packet(client_id, generation, Packet(PubAck{
				packet_id: p.packet_id
			}))
		}
		.exactly_once {
			b.mu.lock()
			defer { b.mu.unlock() }
			mut s := b.clients[client_id] or { return }
			if s.closed || s.generation != generation {
				return
			}
			// A retransmission must not be routed twice.
			if p.packet_id !in s.incoming {
				s.incoming[p.packet_id] = p
			}
			data := Packet(PubRec{
				packet_id: p.packet_id
			}).encode(s.version) or { return }
			s.outbox.try_push(data)
		}
	}
}

// handle_pubrel completes an inbound QoS 2 publish and routes it.
fn (mut b Broker) handle_pubrel(client_id string, generation int, p PubRel) {
	if msg := b.take_incoming(client_id, generation, p.packet_id) {
		b.accept_message(client_id, msg)
	}
}

// take_incoming removes a stored QoS 2 message and answers PUBREL with
// PUBCOMP.
fn (mut b Broker) take_incoming(client_id string, generation int, packet_id u16) ?Publish {
	b.mu.lock()
	defer { b.mu.unlock() }
	mut s := b.clients[client_id] or { return none }
	if s.closed || s.generation != generation {
		return none
	}
	msg := s.incoming[packet_id] or { Publish{} }
	s.incoming.delete(packet_id)
	data := Packet(PubComp{
		packet_id: packet_id
	}).encode(s.version) or { return none }
	s.outbox.try_push(data)
	if msg.topic == '' {
		return none
	}
	return msg
}

// handle_puback releases a QoS 1 delivery to a subscriber.
fn (mut b Broker) handle_puback(client_id string, generation int, p PubAck) {
	b.mu.lock()
	defer { b.mu.unlock() }
	mut s := b.clients[client_id] or { return }
	if s.closed || s.generation != generation {
		return
	}
	s.outgoing.delete(p.packet_id)
}

// handle_pubrec answers a subscriber's PUBREC with PUBREL.
fn (mut b Broker) handle_pubrec(client_id string, generation int, p PubRec) {
	b.mu.lock()
	defer { b.mu.unlock() }
	mut s := b.clients[client_id] or { return }
	if s.closed || s.generation != generation {
		return
	}
	if p.reason_code >= 0x80 {
		s.outgoing.delete(p.packet_id)
		return
	}
	data := Packet(PubRel{
		packet_id: p.packet_id
	}).encode(s.version) or { return }
	s.outbox.try_push(data)
}

// handle_pubcomp releases a QoS 2 delivery to a subscriber.
fn (mut b Broker) handle_pubcomp(client_id string, generation int, p PubComp) {
	b.mu.lock()
	defer { b.mu.unlock() }
	mut s := b.clients[client_id] or { return }
	if s.closed || s.generation != generation {
		return
	}
	s.outgoing.delete(p.packet_id)
}

// handle_subscribe registers subscriptions, answers SUBACK and delivers the
// retained messages that match each new filter.
fn (mut b Broker) handle_subscribe(client_id string, generation int, p Subscribe) {
	mut retained := []RetainedDelivery{}
	b.mu.lock()
	mut s := b.clients[client_id] or {
		b.mu.unlock()
		return
	}
	if s.closed || s.generation != generation {
		b.mu.unlock()
		return
	}
	mut codes := []u8{cap: p.subscriptions.len}
	for sub in p.subscriptions {
		if !valid_filter(sub.filter) {
			codes << if s.version == .v5_0 { u8(0x8f) } else { u8(0x80) }
			continue
		}
		existed := sub.filter in s.subscriptions
		s.subscriptions[sub.filter] = sub
		codes << u8(sub.qos)
		send_retained := if s.version == .v5_0 {
			sub.retain_handling == 0 || (sub.retain_handling == 1 && !existed)
		} else {
			true
		}
		if send_retained {
			for topic in b.retained_map.keys() {
				msg := b.retained_map[topic] or { continue }
				if filter_matches(sub.filter, topic) {
					retained << RetainedDelivery{
						client_id: client_id
						message:   msg
						qos:       lower_qos(msg.qos, sub.qos)
					}
				}
			}
		}
	}
	data := Packet(SubAck{
		packet_id:    p.packet_id
		reason_codes: codes
	}).encode(s.version) or {
		b.mu.unlock()
		return
	}
	s.outbox.try_push(data)
	b.mu.unlock()
	for r in retained {
		b.deliver_to(r.client_id, generation, r.message, r.qos, true)
	}
}

// handle_unsubscribe removes filters and answers UNSUBACK.
fn (mut b Broker) handle_unsubscribe(client_id string, generation int, p Unsubscribe) {
	b.mu.lock()
	defer { b.mu.unlock() }
	mut s := b.clients[client_id] or { return }
	if s.closed || s.generation != generation {
		return
	}
	mut codes := []u8{cap: p.filters.len}
	for f in p.filters {
		if f in s.subscriptions {
			s.subscriptions.delete(f)
			codes << u8(0)
		} else {
			codes << if s.version == .v5_0 { u8(0x11) } else { u8(0) }
		}
	}
	data := Packet(UnsubAck{
		packet_id:    p.packet_id
		reason_codes: codes
	}).encode(s.version) or { return }
	s.outbox.try_push(data)
}

// lower_qos returns the lower of two QoS values.
fn lower_qos(a QoS, b QoS) QoS {
	return if int(a) <= int(b) { a } else { b }
}

// valid_topic_name reports whether t can name a publication topic.
fn valid_topic_name(t string) bool {
	return t != '' && !t.contains('+') && !t.contains('#')
}

// valid_filter reports whether f is a well-formed subscription filter:
// `#` only as the last whole level, `+` only as a whole level.
fn valid_filter(f string) bool {
	if f == '' {
		return false
	}
	levels := f.split('/')
	for i, level in levels {
		if level == '#' {
			if i != levels.len - 1 {
				return false
			}
		} else if level != '+' && (level.contains('#') || level.contains('+')) {
			return false
		}
	}
	return true
}

// filter_matches reports whether topic matches a subscription filter. A
// leading wildcard does not match `$`-prefixed topics, as the specification
// requires.
fn filter_matches(filter string, topic string) bool {
	if filter == topic {
		return true
	}
	f := filter.split('/')
	t := topic.split('/')
	if topic.starts_with('$') && (f[0] == '#' || f[0] == '+') {
		return false
	}
	mut i := 0
	for i < f.len {
		if f[i] == '#' {
			return true
		}
		if i >= t.len {
			return false
		}
		if f[i] != '+' && f[i] != t[i] {
			return false
		}
		i++
	}
	return i == t.len
}

// connect_error_code maps an open_session error to a CONNACK reason code.
fn connect_error_code(err IError, version ProtocolVersion) u8 {
	id_rejected := err.msg().contains('client id')
	if version == .v5_0 {
		return if id_rejected { u8(0x85) } else { u8(0x89) }
	}
	return if id_rejected { u8(0x02) } else { u8(0x03) }
}

// write_connack sends one CONNACK.
fn write_connack(mut conn net.Connection, version ProtocolVersion, reason u8, session_present bool, props []Property) ! {
	write_all(mut conn, Packet(ConnAck{
		session_present: session_present
		reason_code:     reason
		properties:      props
	}).encode(version)!)!
}

// read_frame reads one complete MQTT frame and returns its raw bytes.
fn read_frame(mut conn net.Connection) ![]u8 {
	header := read_exact(mut conn, 1)!
	mut length_bytes := []u8{cap: 4}
	mut remaining := u32(0)
	mut multiplier := u32(1)
	mut complete := false
	for _ in 0 .. 4 {
		b := read_exact(mut conn, 1)!
		length_bytes << b[0]
		remaining += u32(b[0] & 0x7f) * multiplier
		if b[0] & 0x80 == 0 {
			complete = true
			break
		}
		multiplier *= 128
	}
	if !complete {
		return err_bad_remaining_length
	}
	body := read_exact(mut conn, int(remaining))!
	mut data := []u8{cap: 1 + length_bytes.len + body.len}
	data << header[0]
	data << length_bytes
	data << body
	return data
}

// connect_level returns the protocol level byte of a raw CONNECT frame.
fn connect_level(data []u8) !u8 {
	if data.len < 2 || data[0] >> 4 != u8(PacketType.connect) {
		return err_bad_packet_type
	}
	mut pos := 1
	for pos < data.len && pos <= 4 {
		b := data[pos]
		pos++
		if b & 0x80 == 0 {
			break
		}
	}
	// The body starts with a length-prefixed protocol name.
	if pos + 6 > data.len {
		return err_short_packet
	}
	if data[pos + 2..pos + 6].bytestr() != 'MQTT' {
		return err_bad_packet_type
	}
	return data[pos + 6]
}
