module mqtt

import net
import sync
import time

// MessageHandler receives application messages from the broker. It runs on
// the client's reader thread, so it must not block for long.
pub type MessageHandler = fn (topic string, payload []u8)

// DisconnectHandler is called once when the connection ends, with the reason.
// A clean local disconnect passes none.
pub type DisconnectHandler = fn (reason ?IError)

// Ack is an acknowledgement routed back to the client call waiting for it.
struct Ack {
	packet_type  PacketType
	reason_code  u8
	reason_codes []u8
	closed       bool
}

// ClientOptions configures a Client.
@[params]
pub struct ClientOptions {
pub mut:
	// connect holds the CONNECT fields: client id, credentials, will and
	// protocol version.
	connect ConnectOptions
	// ack_timeout bounds how long publish/subscribe wait for the broker.
	ack_timeout time.Duration = 10 * time.second
	// ping_interval is how often a PINGREQ is sent. It defaults to half the
	// keep-alive, as the specification recommends.
	ping_interval time.Duration
	// on_message is called for every application message received.
	on_message MessageHandler = nil
	// on_disconnect is called once when the connection ends.
	on_disconnect DisconnectHandler = nil
}

// Client is an MQTT client over any net.Connection, such as TCP or TLS.
pub struct Client {
pub mut:
	options ClientOptions
mut:
	conn        net.Connection
	tcp         &net.TcpConn = unsafe { nil } // conn, when dial_tcp made it
	write_mu    &sync.Mutex  = unsafe { nil }
	state_mu    &sync.Mutex  = unsafe { nil }
	pending     map[u16]chan Ack
	incoming    map[u16]Publish
	next_id     u16 = 1
	closed      bool
	connected   bool
	reading     bool // read_loop runs, and closes conn when it ends
	released    bool // conn was closed; guarded by write_mu
	last_write  time.Time
	reader_done chan bool
}

// new_client returns a Client using conn for transport. Call connect to run the
// MQTT handshake and start the background reader.
pub fn new_client(conn net.Connection, options ClientOptions) &Client {
	return &Client{
		conn:        conn
		options:     options
		write_mu:    &sync.Mutex{}
		state_mu:    &sync.Mutex{}
		pending:     map[u16]chan Ack{}
		incoming:    map[u16]Publish{}
		last_write:  time.now()
		reader_done: chan bool{cap: 1}
	}
}

// dial_tcp connects to a plain TCP MQTT broker and completes the handshake.
pub fn dial_tcp(address string, options ClientOptions) !&Client {
	conn := net.dial_tcp(address)!
	mut client := new_client(conn, options)
	client.tcp = conn
	client.connect() or {
		client.close_connection()
		return err
	}
	return client
}

// connect sends CONNECT, waits for CONNACK, and starts the reader and ping
// threads on success.
pub fn (mut c Client) connect() !ConnAck {
	c.write_packet(Connect{
		options: c.options.connect
	})!
	reply := c.read_packet()!
	ack := match reply {
		ConnAck { reply }
		else {
			c.close_connection()
			return error('mqtt: expected CONNACK, got ${reply.packet_type()}')
		}
	}
	if ack.reason_code != 0 {
		c.close_connection()
		return error('mqtt: broker refused the connection (reason code 0x${ack.reason_code.hex()})')
	}
	ping_interval := negotiated_ping_interval(c.options, ack)
	if c.tcp != unsafe { nil } {
		// The broker can be silent until it answers the next ping.
		c.tcp.set_read_timeout(if ping_interval > 0 {
			ping_interval + c.options.ack_timeout
		} else {
			net.infinite_timeout
		})
	}
	c.state_mu.lock()
	c.connected = true
	c.reading = true
	c.state_mu.unlock()
	spawn read_loop(mut c)
	spawn ping_loop(mut c, ping_interval)
	return ack
}

// is_connected reports whether the handshake succeeded and the connection is
// still open.
pub fn (mut c Client) is_connected() bool {
	c.state_mu.lock()
	defer { c.state_mu.unlock() }
	return c.connected && !c.closed
}

fn (mut c Client) is_closed() bool {
	c.state_mu.lock()
	defer { c.state_mu.unlock() }
	return c.closed
}

// publish sends payload to topic, waiting for the broker acknowledgement that
// the requested QoS requires.
pub fn (mut c Client) publish(topic string, payload []u8, qos QoS, retain bool) ! {
	c.publish_message(Publish{
		topic:   topic
		payload: payload
		qos:     qos
		retain:  retain
	})!
}

// publish_string sends text to topic, a convenience over publish.
pub fn (mut c Client) publish_string(topic string, text string, qos QoS, retain bool) ! {
	c.publish(topic, text.bytes(), qos, retain)!
}

// publish_message sends p, filling in a packet identifier and completing the
// QoS handshake as needed.
pub fn (mut c Client) publish_message(p Publish) ! {
	mut msg := p
	ch := chan Ack{cap: 1}
	packet_id := c.allocate_pending(ch)!
	if msg.qos == .at_most_once {
		// QoS 0 has no acknowledgement; the reservation is not needed.
		c.release_pending(packet_id)
		c.write_packet(Packet(msg))!
		return
	}
	defer {
		c.release_pending(packet_id)
	}
	if msg.qos == .at_least_once {
		msg.packet_id = packet_id
		c.write_packet(Packet(msg))!
		ack := c.wait_ack(ch, .puback)!
		if ack.reason_code >= 0x80 {
			return error('mqtt: publish rejected (reason code 0x${ack.reason_code.hex()})')
		}
	} else {
		msg.packet_id = packet_id
		c.write_packet(Packet(msg))!
		first := c.wait_ack(ch, .pubrec)!
		if first.reason_code >= 0x80 {
			return error('mqtt: publish rejected (reason code 0x${first.reason_code.hex()})')
		}
		c.write_packet(Packet(PubRel{
			packet_id: packet_id
		}))!
		second := c.wait_ack(ch, .pubcomp)!
		if second.reason_code >= 0x80 {
			return error('mqtt: publish rejected (reason code 0x${second.reason_code.hex()})')
		}
	}
}

// subscribe sends SUBSCRIBE and returns the broker's SUBACK.
pub fn (mut c Client) subscribe(subscriptions []Subscription) !SubAck {
	ch := chan Ack{cap: 1}
	packet_id := c.allocate_pending(ch)!
	defer { c.release_pending(packet_id) }
	c.write_packet(Packet(Subscribe{
		packet_id:     packet_id
		subscriptions: subscriptions
	}))!
	ack := c.wait_ack(ch, .suback)!
	if ack.reason_codes.len != subscriptions.len || ack.reason_codes.any(it >= 0x80) {
		return error('mqtt: subscription rejected (reason codes ${ack.reason_codes})')
	}
	return SubAck{
		packet_id:    packet_id
		reason_codes: ack.reason_codes
	}
}

// subscribe_topics subscribes to filters at the same QoS.
pub fn (mut c Client) subscribe_topics(filters []string, qos QoS) !SubAck {
	return c.subscribe(filters.map(Subscription{
		filter: it
		qos:    qos
	}))
}

// unsubscribe cancels filters and returns the broker's UNSUBACK.
pub fn (mut c Client) unsubscribe(filters []string) !UnsubAck {
	ch := chan Ack{cap: 1}
	packet_id := c.allocate_pending(ch)!
	defer { c.release_pending(packet_id) }
	c.write_packet(Packet(Unsubscribe{
		packet_id: packet_id
		filters:   filters
	}))!
	ack := c.wait_ack(ch, .unsuback)!
	if c.options.connect.version == .v5_0 && (ack.reason_codes.len != filters.len || ack.reason_codes.any(it >= 0x80)) {
		return error('mqtt: unsubscription rejected (reason codes ${ack.reason_codes})')
	}
	return UnsubAck{
		packet_id:    packet_id
		reason_codes: ack.reason_codes
	}
}

// disconnect sends DISCONNECT and closes the connection. The will message is
// not published on a clean disconnect.
pub fn (mut c Client) disconnect() ! {
	if !c.is_closed() {
		c.write_packet(Packet(Disconnect{})) or {}
	}
	if c.close_connection() {
		c.notify_disconnect(none)
	}
}

fn (c &Client) notify_disconnect(reason ?IError) {
	handler := c.options.on_disconnect
	if handler != nil {
		handler(reason)
	}
}

// close_connection marks the client closed and ends the connection. While the
// reader thread uses a TCP socket, it is only shut down here: read_loop closes
// it. Otherwise the reader could continue on a new connection that got the
// same file descriptor.
fn (mut c Client) close_connection() bool {
	c.state_mu.lock()
	if c.closed {
		c.state_mu.unlock()
		return false
	}
	c.closed = true
	c.connected = false
	channels := c.pending.values()
	c.pending.clear()
	c.incoming.clear()
	if c.reading && c.conn is net.TcpConn {
		// read_loop cannot release the socket before state_mu is unlocked.
		net.shutdown(c.conn.sock.handle)
	}
	release := !c.reading || c.conn !is net.TcpConn
	c.state_mu.unlock()
	for ch in channels {
		ch.try_push(Ack{
			closed: true
		})
	}
	if release {
		c.release_connection()
	}
	return true
}

// release_connection closes the transport once, when no write is in progress.
fn (mut c Client) release_connection() {
	c.write_mu.lock()
	defer { c.write_mu.unlock() }
	if c.released {
		return
	}
	c.released = true
	c.conn.close() or {}
}

// allocate_pending reserves a packet identifier and registers ch for its
// acknowledgement. ch must have capacity 1: route_ack pushes without blocking,
// and a broker can answer before the waiter starts receiving.
fn (mut c Client) allocate_pending(ch chan Ack) !u16 {
	c.state_mu.lock()
	defer { c.state_mu.unlock() }
	if c.closed {
		return err_closed
	}
	for _ in 0 .. 65535 {
		c.next_id++
		if c.next_id == 0 {
			c.next_id = 1
		}
		if c.next_id !in c.pending {
			c.pending[c.next_id] = ch
			return c.next_id
		}
	}
	return error('mqtt: no free packet identifier')
}

fn (mut c Client) release_pending(packet_id u16) {
	c.state_mu.lock()
	c.pending.delete(packet_id)
	c.state_mu.unlock()
}

fn (mut c Client) wait_ack(ch chan Ack, expected PacketType) !Ack {
	select {
		ack := <-ch {
			if ack.closed {
				return err_closed
			}
			if ack.packet_type != expected {
				return error('mqtt: expected ${expected}, got ${ack.packet_type}')
			}
			return ack
		}
		c.options.ack_timeout {
			return err_ack_timeout
		}
	}
	return err_ack_timeout
}

// route_ack hands an acknowledgement to the thread waiting for it.
fn (mut c Client) route_ack(p Packet) {
	ack := match p {
		PubAck {
			Ack{
				packet_type: .puback
				reason_code: p.reason_code
			}
		}
		PubRec {
			Ack{
				packet_type: .pubrec
				reason_code: p.reason_code
			}
		}
		PubRel {
			Ack{
				packet_type: .pubrel
				reason_code: p.reason_code
			}
		}
		PubComp {
			Ack{
				packet_type: .pubcomp
				reason_code: p.reason_code
			}
		}
		SubAck {
			Ack{
				packet_type:  .suback
				reason_codes: p.reason_codes
			}
		}
		UnsubAck {
			Ack{
				packet_type:  .unsuback
				reason_codes: p.reason_codes
			}
		}
		else { return }
	}
	id := match p {
		PubAck { p.packet_id }
		PubRec { p.packet_id }
		PubRel { p.packet_id }
		PubComp { p.packet_id }
		SubAck { p.packet_id }
		UnsubAck { p.packet_id }
		else { u16(0) }
	}
	if id == 0 {
		return
	}
	c.state_mu.lock()
	ch := c.pending[id] or {
		c.state_mu.unlock()
		return
	}
	c.state_mu.unlock()
	ch.try_push(ack)
}

// deliver calls the message handler.
fn (mut c Client) deliver(p Publish) {
	handler := c.options.on_message
	if handler != nil {
		handler(p.topic, p.payload)
	}
}

// handle_packet dispatches one packet received from the broker.
fn (mut c Client) handle_packet(p Packet) ! {
	match p {
		Publish {
			if p.qos == .at_least_once {
				c.write_packet(Packet(PubAck{
					packet_id: p.packet_id
				}))!
				c.deliver(p)
			} else if p.qos == .exactly_once {
				c.write_packet(Packet(PubRec{
					packet_id: p.packet_id
				}))!
				c.state_mu.lock()
				c.incoming[p.packet_id] = p
				c.state_mu.unlock()
			} else {
				c.deliver(p)
			}
		}
		PubRel {
			c.state_mu.lock()
			stored := c.incoming[p.packet_id] or { Publish{} }
			c.incoming.delete(p.packet_id)
			c.state_mu.unlock()
			c.write_packet(Packet(PubComp{
				packet_id: p.packet_id
			}))!
			if stored.topic != '' {
				c.deliver(stored)
			}
		}
		PubAck, PubRec, PubComp, SubAck, UnsubAck {
			c.route_ack(p)
		}
		PingResp {}
		Disconnect {
			if c.close_connection() {
				if p.reason_code == 0 {
					c.notify_disconnect(none)
				} else {
					c.notify_disconnect(error('mqtt: broker disconnected (reason code 0x${p.reason_code.hex()})'))
				}
			}
		}
		else {}
	}
}

// write_all writes all of data to conn.
fn write_all(mut conn net.Connection, data []u8) ! {
	mut written := 0
	for written < data.len {
		n := conn.write(data[written..])!
		if n == 0 {
			return err_closed
		}
		written += n
	}
}

// write_packet serialises p and writes all of it, serialising writers.
fn (mut c Client) write_packet(p Packet) ! {
	data := p.encode(c.options.connect.version)!
	c.write_mu.lock()
	defer { c.write_mu.unlock() }
	if c.released {
		return err_closed
	}
	write_all(mut c.conn, data)!
	c.last_write = time.now()
}

// read_exact reads exactly n bytes from conn.
fn read_exact(mut conn net.Connection, n int) ![]u8 {
	mut buf := []u8{len: n}
	mut pos := 0
	for pos < n {
		read := conn.read(mut buf[pos..])!
		if read <= 0 {
			return err_closed
		}
		pos += read
	}
	return buf
}

// read_packet_from reads one complete MQTT packet from conn.
fn read_packet_from(mut conn net.Connection, version ProtocolVersion) !Packet {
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
	return decode_with_version(data, version)
}

// read_packet reads one complete MQTT packet from the client connection.
fn (mut c Client) read_packet() !Packet {
	return read_packet_from(mut c.conn, c.options.connect.version)
}

// read_loop reads packets until the connection closes.
fn read_loop(mut c Client) {
	for {
		if c.is_closed() {
			break
		}
		p := c.read_packet() or {
			if c.close_connection() {
				c.notify_disconnect(err)
			}
			break
		}
		c.handle_packet(p) or {
			if c.close_connection() {
				c.notify_disconnect(err)
			}
			break
		}
	}
	// Wait for a close_connection that is shutting the socket down.
	c.state_mu.lock()
	c.reading = false
	c.state_mu.unlock()
	c.release_connection()
	c.reader_done.try_push(true)
}

fn negotiated_ping_interval(options ClientOptions, ack ConnAck) time.Duration {
	mut keep_alive := options.connect.keep_alive
	mut overridden := false
	for prop in ack.properties {
		if prop.id == .server_keep_alive && prop.value is u16 {
			overridden = true
			keep_alive = time.Duration(prop.value) * time.second
			break
		}
	}
	if options.ping_interval > 0 && (!overridden || keep_alive == 0 || options.ping_interval < keep_alive) {
		return options.ping_interval
	}
	return keep_alive / 2
}

// ping_loop keeps the connection alive by sending PINGREQ while it is open.
fn ping_loop(mut c Client, interval time.Duration) {
	if interval <= 0 { return }
	for !c.is_closed() {
		time.sleep(interval)
		if c.is_closed() {
			return
		}
		c.write_packet(Packet(PingReq{})) or { return }
	}
}
