module mqtt

import encoding.utf8
import time

// bool_u8 returns 1 for true and 0 for false, for bit flags.
fn bool_u8(b bool) u8 {
	return if b { u8(1) } else { u8(0) }
}

// qos_from_int validates a QoS field taken from the wire.
fn qos_from_int(n int) !QoS {
	return match n {
		0 { QoS.at_most_once }
		1 { QoS.at_least_once }
		2 { QoS.exactly_once }
		else { return err_bad_packet_type }
	}
}

// u16_bytes returns n in network byte order.
fn u16_bytes(n u16) []u8 {
	return [u8(n >> 8), u8(n)]
}

// u32_bytes returns n in network byte order.
fn u32_bytes(n u32) []u8 {
	return [u8(n >> 24), u8(n >> 16), u8(n >> 8), u8(n)]
}

// encode_variable_int encodes n as an MQTT variable byte integer: seven bits
// per byte, least significant group first, high bit set while more follow.
pub fn encode_variable_int(n u32) []u8 {
	mut value := n
	mut out := []u8{cap: 4}
	for {
		mut b := u8(value & 0x7f)
		value >>= 7
		if value > 0 {
			b |= 0x80
		}
		out << b
		if value == 0 {
			break
		}
	}
	return out
}

// PacketReader decodes the fields of one MQTT packet from a byte buffer.
pub struct PacketReader {
pub mut:
	data []u8
	pos  int
}

// new_packet_reader returns a reader positioned at the start of data.
pub fn new_packet_reader(data []u8) PacketReader {
	return PacketReader{
		data: data
	}
}

// remaining returns how many bytes are left to read.
pub fn (r &PacketReader) remaining() int {
	return r.data.len - r.pos
}

fn (mut r PacketReader) read_u8() !u8 {
	if r.pos >= r.data.len {
		return err_short_packet
	}
	b := r.data[r.pos]
	r.pos++
	return b
}

fn (mut r PacketReader) read_u16() !u16 {
	if r.pos + 2 > r.data.len {
		return err_short_packet
	}
	n := u16(r.data[r.pos]) << 8 | u16(r.data[r.pos + 1])
	r.pos += 2
	return n
}

fn (mut r PacketReader) read_u32() !u32 {
	if r.pos + 4 > r.data.len {
		return err_short_packet
	}
	n := u32(r.data[r.pos]) << 24 | u32(r.data[r.pos + 1]) << 16 | u32(r.data[r.pos + 2]) << 8 | u32(r.data[r.pos + 3])
	r.pos += 4
	return n
}

fn (mut r PacketReader) read_variable_int() !u32 {
	mut value := u32(0)
	mut multiplier := u32(1)
	for _ in 0 .. 4 {
		b := r.read_u8()!
		value += u32(b & 0x7f) * multiplier
		if b & 0x80 == 0 {
			return value
		}
		multiplier *= 128
	}
	return err_bad_remaining_length
}

fn (mut r PacketReader) read_bytes(n int) ![]u8 {
	if n < 0 || r.pos + n > r.data.len {
		return err_short_packet
	}
	bytes := r.data[r.pos..r.pos + n].clone()
	r.pos += n
	return bytes
}

// read_string reads a two-byte length prefixed UTF-8 string. MQTT forbids
// invalid UTF-8 and embedded U+0000.
fn (mut r PacketReader) read_string() !string {
	n := r.read_u16()!
	if r.pos + int(n) > r.data.len {
		return err_short_packet
	}
	s := r.data[r.pos..r.pos + int(n)].bytestr()
	r.pos += int(n)
	if s.contains('\x00') || !utf8.validate_str(s) {
		return err_bad_utf8
	}
	return s
}

// read_binary reads a two-byte length prefixed byte blob. Unlike read_string it
// performs no UTF-8 validation.
fn (mut r PacketReader) read_binary() !string {
	n := r.read_u16()!
	if r.pos + int(n) > r.data.len {
		return err_short_packet
	}
	s := r.data[r.pos..r.pos + int(n)].bytestr()
	r.pos += int(n)
	return s
}

fn (mut r PacketReader) read_rest() []u8 {
	rest := r.data[r.pos..].clone()
	r.pos = r.data.len
	return rest
}

// Connect carries the fields of a CONNECT packet.
pub struct Connect {
pub:
	options ConnectOptions
}

// ConnAck carries the broker's answer to CONNECT.
pub struct ConnAck {
pub:
	session_present bool
	reason_code     u8
	properties      []Property
}

// Publish carries an application message.
pub struct Publish {
pub mut:
	topic      string
	payload    []u8
	qos        QoS
	retain     bool
	dup        bool
	packet_id  u16
	properties []Property
}

// PubAck acknowledges a QoS 1 PUBLISH.
pub struct PubAck {
pub:
	packet_id   u16
	reason_code u8
	properties  []Property
}

// PubRec is the first half of the QoS 2 handshake.
pub struct PubRec {
pub:
	packet_id   u16
	reason_code u8
	properties  []Property
}

// PubRel releases a QoS 2 message.
pub struct PubRel {
pub:
	packet_id   u16
	reason_code u8
	properties  []Property
}

// PubComp completes the QoS 2 handshake.
pub struct PubComp {
pub:
	packet_id   u16
	reason_code u8
	properties  []Property
}

// Subscription is one topic filter requested by SUBSCRIBE.
pub struct Subscription {
pub:
	filter              string
	qos                 QoS
	no_local            bool
	retain_as_published bool
	retain_handling     u8
}

// Subscribe requests one or more subscriptions.
pub struct Subscribe {
pub:
	packet_id     u16
	subscriptions []Subscription
	properties    []Property
}

// SubAck answers SUBSCRIBE with one reason code per requested filter.
pub struct SubAck {
pub:
	packet_id    u16
	reason_codes []u8
	properties   []Property
}

// Unsubscribe cancels one or more subscriptions.
pub struct Unsubscribe {
pub:
	packet_id  u16
	filters    []string
	properties []Property
}

// UnsubAck answers UNSUBSCRIBE.
pub struct UnsubAck {
pub:
	packet_id    u16
	reason_codes []u8
	properties   []Property
}

// PingReq asks the broker to prove it is still alive.
pub struct PingReq {}

// PingResp answers PINGREQ.
pub struct PingResp {}

// Disconnect ends the session.
pub struct Disconnect {
pub:
	reason_code u8
	properties  []Property
}

// Auth continues an enhanced authentication exchange (MQTT 5 only).
pub struct Auth {
pub:
	reason_code u8
	properties  []Property
}

// Packet is any decoded MQTT control packet.
pub type Packet = Auth
	| ConnAck
	| Connect
	| Disconnect
	| PingReq
	| PingResp
	| PubAck
	| PubComp
	| PubRec
	| PubRel
	| Publish
	| SubAck
	| Subscribe
	| UnsubAck
	| Unsubscribe

// packet_type returns the control packet type of p.
pub fn (p Packet) packet_type() PacketType {
	return match p {
		Connect { .connect }
		ConnAck { .connack }
		Publish { .publish }
		PubAck { .puback }
		PubRec { .pubrec }
		PubRel { .pubrel }
		PubComp { .pubcomp }
		Subscribe { .subscribe }
		SubAck { .suback }
		Unsubscribe { .unsubscribe }
		UnsubAck { .unsuback }
		PingReq { .pingreq }
		PingResp { .pingresp }
		Disconnect { .disconnect }
		Auth { .auth }
	}
}

// flags returns the low nibble of the fixed header for p.
fn (p Packet) flags() u8 {
	return match p {
		Publish { bool_u8(p.dup) << 3 | u8(p.qos) << 1 | bool_u8(p.retain) }
		PubRel, Subscribe, Unsubscribe { u8(2) }
		else { u8(0) }
	}
}

// frame adds the fixed header to a packet body.
fn frame(packet_type PacketType, flags u8, body []u8) []u8 {
	mut out := []u8{cap: body.len + 5}
	out << (u8(packet_type) << 4) | flags
	out << encode_variable_int(u32(body.len))
	out << body
	return out
}

// encode serialises p for the given protocol version.
pub fn (p Packet) encode(version ProtocolVersion) ![]u8 {
	mut body := []u8{}
	match p {
		Connect {
			body = p.options.encode(version)!
		}
		ConnAck {
			body << if p.session_present { u8(1) } else { u8(0) }
			body << p.reason_code
			if version == .v5_0 {
				body << encode_properties(p.properties)!
			}
		}
		Publish {
			if (p.qos != .at_most_once && p.packet_id == 0) || (p.qos == .at_most_once && p.dup) {
				return err_bad_packet_type
			}
			body << encode_utf8_string(p.topic)!
			if p.qos != .at_most_once {
				body << u16_bytes(p.packet_id)
			}
			if version == .v5_0 {
				body << encode_properties(p.properties)!
			}
			body << p.payload
		}
		PubAck {
			body << encode_ack_body(p.packet_id, p.reason_code, p.properties, version)!
		}
		PubRec {
			body << encode_ack_body(p.packet_id, p.reason_code, p.properties, version)!
		}
		PubRel {
			body << encode_ack_body(p.packet_id, p.reason_code, p.properties, version)!
		}
		PubComp {
			body << encode_ack_body(p.packet_id, p.reason_code, p.properties, version)!
		}
		Subscribe {
			body << u16_bytes(p.packet_id)
			if version == .v5_0 {
				body << encode_properties(p.properties)!
			}
			for s in p.subscriptions {
				body << encode_utf8_string(s.filter)!
				if s.retain_handling > 2 || (version == .v3_1_1 && (s.no_local || s.retain_as_published || s.retain_handling != 0)) {
					return err_bad_packet_type
				}
				mut options := u8(s.qos)
				if s.no_local {
					options |= 0x04
				}
				if s.retain_as_published {
					options |= 0x08
				}
				options |= (s.retain_handling & 0x03) << 4
				body << options
			}
		}
		SubAck {
			body << u16_bytes(p.packet_id)
			if version == .v5_0 {
				body << encode_properties(p.properties)!
			}
			body << p.reason_codes
		}
		Unsubscribe {
			body << u16_bytes(p.packet_id)
			if version == .v5_0 {
				body << encode_properties(p.properties)!
			}
			for f in p.filters {
				body << encode_utf8_string(f)!
			}
		}
		UnsubAck {
			body << u16_bytes(p.packet_id)
			if version == .v5_0 {
				body << encode_properties(p.properties)!
				body << p.reason_codes
			}
		}
		PingReq, PingResp {}
		Disconnect {
			if version == .v5_0 {
				body << p.reason_code
				body << encode_properties(p.properties)!
			}
		}
		Auth {
			if version != .v5_0 {
				return err_bad_packet_type
			}
			body << p.reason_code
			body << encode_properties(p.properties)!
		}
	}
	if u32(body.len) > max_remaining_length {
		return err_bad_remaining_length
	}
	return frame(p.packet_type(), p.flags(), body)
}

fn encode_ack_body(packet_id u16, reason_code u8, properties []Property, version ProtocolVersion) ![]u8 {
	mut body := u16_bytes(packet_id)
	if version == .v5_0 {
		body << reason_code
		body << encode_properties(properties)!
	}
	return body
}

// encode serialises the CONNECT packet described by o.
fn (o ConnectOptions) encode(version ProtocolVersion) ![]u8 {
	mut body := []u8{}
	body << encode_utf8_string('MQTT')!
	body << u8(version)
	mut flags := u8(0)
	if o.clean_start {
		flags |= 0x02
	}
	if will := o.will {
		flags |= 0x04
		flags |= u8(will.qos) << 3
		if will.retain {
			flags |= 0x20
		}
	}
	if o.username != '' {
		flags |= 0x80
	}
	if o.password != '' {
		// MQTT-3.1.2-22 (v3.1.1 only): the password flag requires the username
		// flag. MQTT 5.0 (3.1.2.9) allows a password without a username.
		if version == .v3_1_1 && o.username == '' {
			return error('mqtt: password requires a username')
		}
		flags |= 0x40
	}
	body << flags
	mut seconds := i64(o.keep_alive / time.second)
	if seconds < 0 {
		seconds = 0
	}
	if seconds > 65535 {
		seconds = 65535
	}
	body << u16_bytes(u16(seconds))
	if version == .v5_0 {
		mut props := o.properties.clone()
		if o.session_expiry > 0 && !props.any(it.id == .session_expiry_interval) {
			props << session_expiry_property(u32(o.session_expiry / time.second))
		}
		body << encode_properties(props)!
	}
	body << encode_utf8_string(o.client_id)!
	if will := o.will {
		if version == .v5_0 {
			mut will_props := []Property{}
			if will.delay > 0 {
				will_props << Property{
					id:    .will_delay_interval
					value: PropertyValue(u32(will.delay / time.second))
				}
			}
			body << encode_properties(will_props)!
		}
		body << encode_utf8_string(will.topic)!
		body << encode_binary(will.payload.bytestr())!
	}
	if o.username != '' {
		body << encode_utf8_string(o.username)!
	}
	if o.password != '' {
		body << encode_binary(o.password)!
	}
	return body
}

// decode parses one complete MQTT 3.1.1 packet from data.
pub fn decode(data []u8) !Packet {
	return decode_with_version(data, .v3_1_1)
}

// decode_with_version parses one complete MQTT packet for a known protocol
// version. The version is needed because MQTT 5 property blocks are only
// distinguishable from payloads when it is known.
pub fn decode_with_version(data []u8, version ProtocolVersion) !Packet {
	mut r := new_packet_reader(data)
	header := r.read_u8()!
	packet_type_int := int(header >> 4)
	if packet_type_int < 1 || packet_type_int > 15 {
		return err_bad_packet_type
	}
	// The range was checked above, and PacketType is a wire value.
	packet_type := unsafe { PacketType(packet_type_int) }
	flags := header & 0x0f
	remaining := r.read_variable_int()!
	if int(remaining) != r.remaining() {
		return err_short_packet
	}
	p := match packet_type {
		.connect {
			if flags != 0 {
				return err_bad_packet_type
			}
			Packet(Connect{
				options: decode_connect(mut r)!
			})
		}
		.connack {
			if flags != 0 {
				return err_bad_packet_type
			}
			Packet(decode_connack(mut r, version)!)
		}
		.publish {
			Packet(decode_publish(mut r, flags, version)!)
		}
		.puback, .pubrec, .pubrel, .pubcomp {
			expected_flags := if packet_type == .pubrel { u8(2) } else { u8(0) }
			if flags != expected_flags {
				return err_bad_packet_type
			}
			packet_id := r.read_u16()!
			if packet_id == 0 {
				return err_bad_packet_type
			}
			mut reason_code := u8(0)
			mut props := []Property{}
			if r.remaining() > 0 {
				if version != .v5_0 {
					return err_bad_packet_type
				}
				reason_code = r.read_u8()!
				if r.remaining() > 0 {
					props = decode_properties(mut r)!
				}
			}
			match packet_type {
				.puback {
					Packet(PubAck{
						packet_id:   packet_id
						reason_code: reason_code
						properties:  props
					})
				}
				.pubrec {
					Packet(PubRec{
						packet_id:   packet_id
						reason_code: reason_code
						properties:  props
					})
				}
				.pubrel {
					Packet(PubRel{
						packet_id:   packet_id
						reason_code: reason_code
						properties:  props
					})
				}
				else {
					Packet(PubComp{
						packet_id:   packet_id
						reason_code: reason_code
						properties:  props
					})
				}
			}
		}
		.subscribe {
			if flags != 2 {
				return err_bad_packet_type
			}
			packet_id := r.read_u16()!
			if packet_id == 0 {
				return err_bad_packet_type
			}
			mut props := []Property{}
			if version == .v5_0 {
				props = decode_properties(mut r)!
			}
			mut subs := []Subscription{}
			for r.remaining() > 0 {
				filter := r.read_string()!
				options := r.read_u8()!
				if options & 0xc0 != 0 || options & 0x30 == 0x30 || (version == .v3_1_1 && options & 0xfc != 0) {
					return err_bad_packet_type
				}
				subs << Subscription{
					filter:              filter
					qos:                 qos_from_int(options & 0x03)!
					no_local:            options & 0x04 != 0
					retain_as_published: options & 0x08 != 0
					retain_handling:     (options >> 4) & 0x03
				}
			}
			Packet(Subscribe{
				packet_id:     packet_id
				subscriptions: subs
				properties:    props
			})
		}
		.suback {
			if flags != 0 {
				return err_bad_packet_type
			}
			packet_id := r.read_u16()!
			if packet_id == 0 {
				return err_bad_packet_type
			}
			mut props := []Property{}
			if version == .v5_0 {
				props = decode_properties(mut r)!
			}
			Packet(SubAck{
				packet_id:    packet_id
				reason_codes: r.read_rest()
				properties:   props
			})
		}
		.unsubscribe {
			if flags != 2 {
				return err_bad_packet_type
			}
			packet_id := r.read_u16()!
			if packet_id == 0 {
				return err_bad_packet_type
			}
			mut props := []Property{}
			if version == .v5_0 {
				props = decode_properties(mut r)!
			}
			mut filters := []string{}
			for r.remaining() > 0 {
				filters << r.read_string()!
			}
			Packet(Unsubscribe{
				packet_id:  packet_id
				filters:    filters
				properties: props
			})
		}
		.unsuback {
			if flags != 0 {
				return err_bad_packet_type
			}
			packet_id := r.read_u16()!
			if packet_id == 0 {
				return err_bad_packet_type
			}
			mut props := []Property{}
			mut codes := []u8{}
			if version == .v5_0 {
				props = decode_properties(mut r)!
				codes = r.read_rest()
			}
			Packet(UnsubAck{
				packet_id:    packet_id
				reason_codes: codes
				properties:   props
			})
		}
		.pingreq {
			if flags != 0 || r.remaining() != 0 {
				return err_bad_packet_type
			}
			Packet(PingReq{})
		}
		.pingresp {
			if flags != 0 || r.remaining() != 0 {
				return err_bad_packet_type
			}
			Packet(PingResp{})
		}
		.disconnect {
			if flags != 0 {
				return err_bad_packet_type
			}
			mut reason_code := u8(0)
			mut props := []Property{}
			if r.remaining() > 0 {
				if version != .v5_0 {
					return err_bad_packet_type
				}
				reason_code = r.read_u8()!
				if r.remaining() > 0 {
					props = decode_properties(mut r)!
				}
			}
			Packet(Disconnect{
				reason_code: reason_code
				properties:  props
			})
		}
		.auth {
			if flags != 0 || version != .v5_0 {
				return err_bad_packet_type
			}
			reason_code := if r.remaining() > 0 { r.read_u8()! } else { u8(0) }
			props := if r.remaining() > 0 { decode_properties(mut r)! } else { []Property{} }
			Packet(Auth{
				reason_code: reason_code
				properties:  props
			})
		}
	}
	if r.remaining() != 0 {
		return err_short_packet
	}
	return p
}

fn decode_connack(mut r PacketReader, version ProtocolVersion) !ConnAck {
	flags := r.read_u8()!
	if flags & 0xfe != 0 {
		return err_bad_packet_type
	}
	reason_code := r.read_u8()!
	mut props := []Property{}
	if version == .v5_0 {
		props = decode_properties(mut r)!
	}
	return ConnAck{
		session_present: flags & 0x01 != 0
		reason_code:     reason_code
		properties:      props
	}
}

fn decode_publish(mut r PacketReader, flags u8, version ProtocolVersion) !Publish {
	dup := flags & 0x08 != 0
	qos_int := (flags >> 1) & 0x03
	if qos_int > 2 {
		return err_bad_packet_type
	}
	qos := qos_from_int(qos_int)!
	if qos == .at_most_once && dup {
		return err_bad_packet_type
	}
	retain := flags & 0x01 != 0
	topic := r.read_string()!
	mut packet_id := u16(0)
	if qos != .at_most_once {
		packet_id = r.read_u16()!
		if packet_id == 0 {
			return err_bad_packet_type
		}
	}
	props := if version == .v5_0 { decode_properties(mut r)! } else { []Property{} }
	return Publish{
		topic:      topic
		payload:    r.read_rest()
		qos:        qos
		retain:     retain
		dup:        dup
		packet_id:  packet_id
		properties: props
	}
}

fn decode_connect(mut r PacketReader) !ConnectOptions {
	protocol_name := r.read_string()!
	if protocol_name != 'MQTT' {
		return err_bad_packet_type
	}
	level := r.read_u8()!
	version := match level {
		4 { ProtocolVersion.v3_1_1 }
		5 { ProtocolVersion.v5_0 }
		else { return err_bad_packet_type }
	}
	flags := r.read_u8()!
	if flags & 0x01 != 0 {
		return err_bad_packet_type
	}
	// MQTT-3.1.2-22 (v3.1.1 only): the password flag must be 0 when the
	// username flag is 0. MQTT 5.0 (3.1.2.9) allows a password without a username.
	if version == .v3_1_1 && flags & 0x40 != 0 && flags & 0x80 == 0 {
		return err_bad_packet_type
	}
	will_qos := (flags >> 3) & 0x03
	if flags & 0x04 == 0 && (flags & 0x38 != 0) {
		return err_bad_packet_type
	}
	if will_qos > 2 {
		return err_bad_packet_type
	}
	keep_alive := r.read_u16()!
	mut props := []Property{}
	mut session_expiry := time.Duration(0)
	if version == .v5_0 {
		props = decode_properties(mut r)!
		for p in props {
			if p.id == .session_expiry_interval {
				session_expiry = time.Duration(p.value as u32) * time.second
			}
		}
	}
	client_id := r.read_string()!
	mut will := ?Will(none)
	if flags & 0x04 != 0 {
		mut delay := time.Duration(0)
		if version == .v5_0 {
			for p in decode_properties(mut r)! {
				if p.id == .will_delay_interval {
					delay = time.Duration(p.value as u32) * time.second
				}
			}
		}
		will_topic := r.read_string()!
		will_payload := r.read_binary()!
		will = Will{
			topic:   will_topic
			payload: will_payload.bytes()
			qos:     qos_from_int(will_qos)!
			retain:  flags & 0x20 != 0
			delay:   delay
		}
	}
	mut username := ''
	if flags & 0x80 != 0 {
		username = r.read_string()!
	}
	mut password := ''
	if flags & 0x40 != 0 {
		password = r.read_binary()!
	}
	return ConnectOptions{
		client_id:      client_id
		version:        version
		clean_start:    flags & 0x02 != 0
		keep_alive:     time.Duration(keep_alive) * time.second
		username:       username
		password:       password
		will:           will
		session_expiry: session_expiry
		properties:     props
	}
}

// encode_utf8_string writes s with its two-byte length prefix.
fn encode_utf8_string(s string) ![]u8 {
	if !utf8.validate_str(s) || s.contains('\x00') {
		return err_bad_utf8
	}
	return encode_binary(s)
}

fn encode_binary(s string) ![]u8 {
	if s.len > 0xffff {
		return error('mqtt: field exceeds 65535 bytes')
	}
	mut out := []u8{cap: s.len + 2}
	out << u16_bytes(u16(s.len))
	out << s.bytes()
	return out
}
