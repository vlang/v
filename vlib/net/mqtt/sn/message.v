module sn

// MsgReader decodes MQTT-SN message fields from a byte buffer.
struct MsgReader {
mut:
	data []u8
	pos  int
}

// remaining returns how many bytes are left to read.
fn (r &MsgReader) remaining() int {
	return r.data.len - r.pos
}

fn (mut r MsgReader) read_u8() !u8 {
	if r.pos >= r.data.len {
		return err_short_message
	}
	b := r.data[r.pos]
	r.pos++
	return b
}

fn (mut r MsgReader) read_u16() !u16 {
	if r.pos + 2 > r.data.len {
		return err_short_message
	}
	n := u16(r.data[r.pos]) << 8 | u16(r.data[r.pos + 1])
	r.pos += 2
	return n
}

fn (mut r MsgReader) read_rest() []u8 {
	rest := r.data[r.pos..].clone()
	r.pos = r.data.len
	return rest
}

// u16_bytes returns n in network byte order.
fn u16_bytes(n u16) []u8 {
	return [u8(n >> 8), u8(n)]
}

// read_return_code reads and validates a return code octet.
fn read_return_code(mut r MsgReader) !ReturnCode {
	b := r.read_u8()!
	return match b {
		0x00 { ReturnCode.accepted }
		0x01 { ReturnCode.rejected_congestion }
		0x02 { ReturnCode.rejected_invalid_topic_id }
		0x03 { ReturnCode.rejected_not_supported }
		else { error('mqtt.sn: invalid return code 0x${b.hex()}') }
	}
}

// Advertise announces a gateway and how long it stays available.
pub struct Advertise {
pub:
	gw_id    u8
	duration u16
}

// SearchGw asks gateways in radio range to identify themselves.
pub struct SearchGw {
pub:
	radius u8
}

// GwInfo answers SEARCHGW. gw_add is the gateway address in the network's
// native form; it is empty when the gateway only identifies itself by id.
pub struct GwInfo {
pub:
	gw_id  u8
	gw_add []u8
}

// Connect starts a session.
pub struct Connect {
pub mut:
	flags       Flags
	protocol_id u8 = 1
	duration    u16
	client_id   string
}

// ConnAck answers CONNECT.
pub struct ConnAck {
pub:
	return_code ReturnCode
}

// WillTopicReq asks the client for its will topic.
pub struct WillTopicReq {}

// WillTopic carries or deletes the will topic. An empty topic deletes it, and
// then the flags field is absent from the wire.
pub struct WillTopic {
pub mut:
	flags Flags
	topic string
}

// WillMsgReq asks the client for its will message.
pub struct WillMsgReq {}

// WillMsg carries the will payload.
pub struct WillMsg {
pub:
	message []u8
}

// Register asks the gateway to assign a topic id to a topic name.
pub struct Register {
pub:
	topic_id   u16
	msg_id     u16
	topic_name string
}

// RegAck answers REGISTER.
pub struct RegAck {
pub:
	topic_id    u16
	msg_id      u16
	return_code ReturnCode
}

// Publish carries an application message.
pub struct Publish {
pub mut:
	flags    Flags
	topic_id u16
	msg_id   u16
	data     []u8
}

// PubAck acknowledges a QoS 1 PUBLISH.
pub struct PubAck {
pub:
	topic_id    u16
	msg_id      u16
	return_code ReturnCode
}

// PubComp completes the QoS 2 handshake.
pub struct PubComp {
pub:
	msg_id u16
}

// PubRec is the first half of the QoS 2 handshake.
pub struct PubRec {
pub:
	msg_id u16
}

// PubRel releases a QoS 2 message.
pub struct PubRel {
pub:
	msg_id u16
}

// Subscribe requests a subscription. topic_name is used for normal and short
// topic id types, topic_id for predefined ones.
pub struct Subscribe {
pub mut:
	flags      Flags
	msg_id     u16
	topic_name string
	topic_id   u16
}

// SubAck answers SUBSCRIBE.
pub struct SubAck {
pub mut:
	flags       Flags
	topic_id    u16
	msg_id      u16
	return_code ReturnCode
}

// Unsubscribe cancels a subscription, with the same topic field rules as
// SUBSCRIBE.
pub struct Unsubscribe {
pub mut:
	flags      Flags
	msg_id     u16
	topic_name string
	topic_id   u16
}

// UnsubAck answers UNSUBSCRIBE.
pub struct UnsubAck {
pub:
	msg_id u16
}

// PingReq checks that the gateway is alive. client_id is optional.
pub struct PingReq {
pub:
	client_id string
}

// PingResp answers PINGREQ.
pub struct PingResp {}

// Disconnect ends the session. duration, when present, asks the gateway to
// keep the session sleeping for that many seconds.
pub struct Disconnect {
pub:
	duration ?u16
}

// WillTopicUpd updates or deletes the will topic, like WILLTOPIC.
pub struct WillTopicUpd {
pub mut:
	flags Flags
	topic string
}

// WillTopicResp answers WILLTOPICUPD.
pub struct WillTopicResp {
pub:
	return_code ReturnCode
}

// WillMsgUpd updates the will payload.
pub struct WillMsgUpd {
pub:
	message []u8
}

// WillMsgResp answers WILLMSGUPD.
pub struct WillMsgResp {
pub:
	return_code ReturnCode
}

// Message is any decoded MQTT-SN message.
pub type Message = Advertise
	| ConnAck
	| Connect
	| Disconnect
	| GwInfo
	| PingReq
	| PingResp
	| PubAck
	| PubComp
	| PubRec
	| PubRel
	| Publish
	| RegAck
	| Register
	| SearchGw
	| SubAck
	| Subscribe
	| UnsubAck
	| Unsubscribe
	| WillMsg
	| WillMsgReq
	| WillMsgResp
	| WillMsgUpd
	| WillTopic
	| WillTopicReq
	| WillTopicResp
	| WillTopicUpd

// msg_type returns the message type of m.
pub fn (m Message) msg_type() MsgType {
	return match m {
		Advertise { .advertise }
		ConnAck { .connack }
		Connect { .connect }
		Disconnect { .disconnect }
		GwInfo { .gwinfo }
		PingReq { .pingreq }
		PingResp { .pingresp }
		PubAck { .puback }
		PubComp { .pubcomp }
		PubRec { .pubrec }
		PubRel { .pubrel }
		Publish { .publish }
		RegAck { .regack }
		Register { .register }
		SearchGw { .searchgw }
		SubAck { .suback }
		Subscribe { .subscribe }
		UnsubAck { .unsuback }
		Unsubscribe { .unsubscribe }
		WillMsg { .willmsg }
		WillMsgReq { .willmsgreq }
		WillMsgResp { .willmsgresp }
		WillMsgUpd { .willmsgupd }
		WillTopic { .willtopic }
		WillTopicReq { .willtopicreq }
		WillTopicResp { .willtopicresp }
		WillTopicUpd { .willtopicupd }
	}
}

// frame prefixes a message body with its length field and message type.
fn frame(msg_type MsgType, body []u8) ![]u8 {
	short_total := body.len + 2
	if short_total <= 255 {
		mut out := []u8{cap: short_total}
		out << u8(short_total)
		out << u8(msg_type)
		out << body
		return out
	}
	long_total := body.len + 4
	if long_total > 65535 {
		return err_too_long
	}
	mut out := []u8{cap: long_total}
	out << u8(0x01)
	out << u8(long_total >> 8)
	out << u8(long_total)
	out << u8(msg_type)
	out << body
	return out
}

// encode serialises m into one complete MQTT-SN message.
pub fn (m Message) encode() ![]u8 {
	mut body := []u8{}
	match m {
		Advertise {
			body << m.gw_id
			body << u16_bytes(m.duration)
		}
		SearchGw {
			body << m.radius
		}
		GwInfo {
			body << m.gw_id
			body << m.gw_add
		}
		Connect {
			body << m.flags.encode()
			body << m.protocol_id
			body << u16_bytes(m.duration)
			body << m.client_id.bytes()
		}
		ConnAck {
			body << u8(m.return_code)
		}
		WillTopicReq, WillMsgReq, PingResp {}
		WillTopic {
			if m.topic != '' {
				body << m.flags.encode()
				body << m.topic.bytes()
			}
		}
		WillMsg {
			body << m.message
		}
		Register {
			body << u16_bytes(m.topic_id)
			body << u16_bytes(m.msg_id)
			body << m.topic_name.bytes()
		}
		RegAck {
			body << u16_bytes(m.topic_id)
			body << u16_bytes(m.msg_id)
			body << u8(m.return_code)
		}
		Publish {
			body << m.flags.encode()
			body << u16_bytes(m.topic_id)
			body << u16_bytes(m.msg_id)
			body << m.data
		}
		PubAck {
			body << u16_bytes(m.topic_id)
			body << u16_bytes(m.msg_id)
			body << u8(m.return_code)
		}
		PubComp, PubRec, PubRel {
			body << u16_bytes(m.msg_id)
		}
		Subscribe {
			body << m.flags.encode()
			body << u16_bytes(m.msg_id)
			if m.flags.topic_id_type == .predefined {
				body << u16_bytes(m.topic_id)
			} else {
				body << m.topic_name.bytes()
			}
		}
		SubAck {
			body << m.flags.encode()
			body << u16_bytes(m.topic_id)
			body << u16_bytes(m.msg_id)
			body << u8(m.return_code)
		}
		Unsubscribe {
			body << m.flags.encode()
			body << u16_bytes(m.msg_id)
			if m.flags.topic_id_type == .predefined {
				body << u16_bytes(m.topic_id)
			} else {
				body << m.topic_name.bytes()
			}
		}
		UnsubAck {
			body << u16_bytes(m.msg_id)
		}
		PingReq {
			body << m.client_id.bytes()
		}
		Disconnect {
			if duration := m.duration {
				body << u16_bytes(duration)
			}
		}
		WillTopicUpd {
			if m.topic != '' {
				body << m.flags.encode()
				body << m.topic.bytes()
			}
		}
		WillTopicResp, WillMsgResp {
			body << u8(m.return_code)
		}
		WillMsgUpd {
			body << m.message
		}
	}
	return frame(m.msg_type(), body)
}

// decode parses one complete MQTT-SN message from data. Trailing bytes are
// rejected: one datagram carries exactly one message.
pub fn decode(data []u8) !Message {
	total, len_size := decode_length(data)!
	if int(total) != data.len {
		return err_bad_length
	}
	if data.len <= len_size {
		return err_short_message
	}
	msg_type := unsafe { MsgType(data[len_size]) }
	mut r := MsgReader{
		data: data[len_size + 1..].clone()
	}
	m := match msg_type {
		.advertise {
			Message(Advertise{
				gw_id:    r.read_u8()!
				duration: r.read_u16()!
			})
		}
		.searchgw {
			Message(SearchGw{
				radius: r.read_u8()!
			})
		}
		.gwinfo {
			Message(GwInfo{
				gw_id:  r.read_u8()!
				gw_add: r.read_rest()
			})
		}
		.connect {
			Message(Connect{
				flags:       decode_flags(r.read_u8()!)!
				protocol_id: r.read_u8()!
				duration:    r.read_u16()!
				client_id:   r.read_rest().bytestr()
			})
		}
		.connack {
			Message(ConnAck{
				return_code: read_return_code(mut r)!
			})
		}
		.willtopicreq {
			Message(WillTopicReq{})
		}
		.willtopic {
			if r.remaining() == 0 {
				Message(WillTopic{})
			} else {
				flags := decode_flags(r.read_u8()!)!
				Message(WillTopic{
					flags: flags
					topic: r.read_rest().bytestr()
				})
			}
		}
		.willmsgreq {
			Message(WillMsgReq{})
		}
		.willmsg {
			Message(WillMsg{
				message: r.read_rest()
			})
		}
		.register {
			Message(Register{
				topic_id:   r.read_u16()!
				msg_id:     r.read_u16()!
				topic_name: r.read_rest().bytestr()
			})
		}
		.regack {
			Message(RegAck{
				topic_id:    r.read_u16()!
				msg_id:      r.read_u16()!
				return_code: read_return_code(mut r)!
			})
		}
		.publish {
			Message(Publish{
				flags:    decode_flags(r.read_u8()!)!
				topic_id: r.read_u16()!
				msg_id:   r.read_u16()!
				data:     r.read_rest()
			})
		}
		.puback {
			Message(PubAck{
				topic_id:    r.read_u16()!
				msg_id:      r.read_u16()!
				return_code: read_return_code(mut r)!
			})
		}
		.pubcomp {
			Message(PubComp{
				msg_id: r.read_u16()!
			})
		}
		.pubrec {
			Message(PubRec{
				msg_id: r.read_u16()!
			})
		}
		.pubrel {
			Message(PubRel{
				msg_id: r.read_u16()!
			})
		}
		.subscribe {
			flags := decode_flags(r.read_u8()!)!
			msg_id := r.read_u16()!
			mut s := Subscribe{
				flags:  flags
				msg_id: msg_id
			}
			if flags.topic_id_type == .predefined {
				s.topic_id = r.read_u16()!
			} else {
				s.topic_name = r.read_rest().bytestr()
			}
			Message(s)
		}
		.suback {
			Message(SubAck{
				flags:       decode_flags(r.read_u8()!)!
				topic_id:    r.read_u16()!
				msg_id:      r.read_u16()!
				return_code: read_return_code(mut r)!
			})
		}
		.unsubscribe {
			flags := decode_flags(r.read_u8()!)!
			msg_id := r.read_u16()!
			mut s := Unsubscribe{
				flags:  flags
				msg_id: msg_id
			}
			if flags.topic_id_type == .predefined {
				s.topic_id = r.read_u16()!
			} else {
				s.topic_name = r.read_rest().bytestr()
			}
			Message(s)
		}
		.unsuback {
			Message(UnsubAck{
				msg_id: r.read_u16()!
			})
		}
		.pingreq {
			Message(PingReq{
				client_id: r.read_rest().bytestr()
			})
		}
		.pingresp {
			Message(PingResp{})
		}
		.disconnect {
			duration := if r.remaining() == 0 { ?u16(none) } else { ?u16(r.read_u16()!) }
			Message(Disconnect{
				duration: duration
			})
		}
		.willtopicupd {
			if r.remaining() == 0 {
				Message(WillTopicUpd{})
			} else {
				flags := decode_flags(r.read_u8()!)!
				Message(WillTopicUpd{
					flags: flags
					topic: r.read_rest().bytestr()
				})
			}
		}
		.willtopicresp {
			Message(WillTopicResp{
				return_code: read_return_code(mut r)!
			})
		}
		.willmsgupd {
			Message(WillMsgUpd{
				message: r.read_rest()
			})
		}
		.willmsgresp {
			Message(WillMsgResp{
				return_code: read_return_code(mut r)!
			})
		}
		else {
			return err_bad_msg_type
		}
	}
	if r.remaining() != 0 {
		return err_bad_length
	}
	return m
}
