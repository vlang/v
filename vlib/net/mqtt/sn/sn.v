// MQTT-SN (MQTT for Sensor Networks) 1.2 codec and UDP client.
//
// MQTT-SN adapts MQTT to wireless sensor networks: it runs over UDP instead of
// TCP, replaces long topic names with short topic ids, and adds gateway
// discovery. This module implements the v1.2 message set and a synchronous
// client that talks to a gateway over UDP.
module sn

import net.mqtt

// MsgType is the message type octet that follows the length field.
pub enum MsgType {
	advertise     = 0x00
	searchgw      = 0x01
	gwinfo        = 0x02
	connect       = 0x04
	connack       = 0x05
	willtopicreq  = 0x06
	willtopic     = 0x07
	willmsgreq    = 0x08
	willmsg       = 0x09
	register      = 0x0a
	regack        = 0x0b
	publish       = 0x0c
	puback        = 0x0d
	pubcomp       = 0x0e
	pubrec        = 0x0f
	pubrel        = 0x10
	subscribe     = 0x12
	suback        = 0x13
	unsubscribe   = 0x14
	unsuback      = 0x15
	pingreq       = 0x16
	pingresp      = 0x17
	disconnect    = 0x18
	willtopicupd  = 0x1a
	willtopicresp = 0x1b
	willmsgupd    = 0x1c
	willmsgresp   = 0x1d
}

// TopicIdType says how the topic field of a message is interpreted.
pub enum TopicIdType {
	// normal is a full topic name (SUBSCRIBE/UNSUBSCRIBE) or a gateway
	// assigned topic id (PUBLISH).
	normal = 0
	// predefined is a topic id from the gateway's predefined table.
	predefined = 1
	// short is a two-character topic name.
	short = 2
}

// ReturnCode is the result a gateway reports for a request.
pub enum ReturnCode {
	accepted                  = 0x00
	rejected_congestion       = 0x01
	rejected_invalid_topic_id = 0x02
	rejected_not_supported    = 0x03
}

// max_client_id_len is the longest client id CONNECT may carry.
pub const max_client_id_len = 23

// max_length is the largest message length the three-octet form describes.
pub const max_length = u16(65535)

// err_short_message is returned when a message ends before its declared fields.
pub const err_short_message = error('mqtt.sn: message is shorter than its fields require')

// err_bad_length is returned when the length field or the message size is invalid.
pub const err_bad_length = error('mqtt.sn: invalid message length')

// err_bad_msg_type is returned for an unknown message type.
pub const err_bad_msg_type = error('mqtt.sn: invalid message type')

// err_bad_flags is returned for reserved flag bits or an invalid return code.
pub const err_bad_flags = error('mqtt.sn: invalid flags')

// err_bad_topic is returned for a short topic name that is not two characters.
pub const err_bad_topic = error('mqtt.sn: invalid topic')

// err_too_long is returned when a message does not fit the length field.
pub const err_too_long = error('mqtt.sn: message is too long')

// err_timeout is returned when the gateway does not answer in time.
pub const err_timeout = error('mqtt.sn: timed out waiting for a gateway response')

// err_no_gateway is returned when no gateway address is known.
pub const err_no_gateway = error('mqtt.sn: no gateway address is configured')

// err_unexpected is returned when a response does not match the request.
pub const err_unexpected = error('mqtt.sn: unexpected gateway response')

// err_closed is returned when the client socket is already closed.
pub const err_closed = error('mqtt.sn: client is closed')

// Flags is the one-octet flag field shared by several messages. Which flags
// are meaningful depends on the message type.
pub struct Flags {
pub mut:
	dup bool
	qos mqtt.QoS
	// qos_minus_one marks QoS -1, which mqtt.QoS cannot represent. It allows a
	// publish before a connection is established.
	qos_minus_one bool
	retain        bool
	will          bool
	clean_session bool
	topic_id_type TopicIdType
}

// qos_bits returns the two QoS bits as they appear on the wire: 3 means -1.
pub fn (f Flags) qos_bits() u8 {
	if f.qos_minus_one {
		return 3
	}
	return u8(f.qos)
}

// encode packs the flags into their wire octet.
pub fn (f Flags) encode() u8 {
	mut b := u8(0)
	if f.dup {
		b |= 0x80
	}
	b |= f.qos_bits() << 5
	if f.retain {
		b |= 0x10
	}
	if f.will {
		b |= 0x08
	}
	if f.clean_session {
		b |= 0x04
	}
	b |= u8(f.topic_id_type)
	return b
}

// decode_flags unpacks a wire flag octet.
pub fn decode_flags(b u8) !Flags {
	qos_bits := (b >> 5) & 0x03
	mut f := Flags{
		dup:           b & 0x80 != 0
		retain:        b & 0x10 != 0
		will:          b & 0x08 != 0
		clean_session: b & 0x04 != 0
	}
	if qos_bits == 3 {
		f.qos_minus_one = true
		f.qos = .at_most_once
	} else {
		// The three QoS values 0, 1 and 2 are exactly mqtt.QoS.
		f.qos = unsafe { mqtt.QoS(qos_bits) }
	}
	topic_id_type := b & 0x03
	if topic_id_type == 3 {
		return err_bad_flags
	}
	f.topic_id_type = unsafe { TopicIdType(topic_id_type) }
	return f
}

// encode_length encodes a total message length as one octet when it fits in
// 255, otherwise as 0x01 followed by the length in network byte order.
pub fn encode_length(len u16) []u8 {
	if len <= 255 {
		return [u8(len)]
	}
	return [u8(0x01), u8(len >> 8), u8(len)]
}

// decode_length parses the length field at the start of data. It returns the
// total message length, which includes the length field itself, and how many
// octets the field occupied (1 or 3). The three-octet form is used by long
// SEARCHGW/PINGREQ messages and by forwarded (encapsulated) packets.
pub fn decode_length(data []u8) !(u16, int) {
	if data.len == 0 {
		return err_short_message
	}
	if data[0] == 0x01 {
		if data.len < 3 {
			return err_short_message
		}
		total := u16(data[1]) << 8 | u16(data[2])
		if total < 4 {
			return err_bad_length
		}
		return total, 3
	}
	total := u16(data[0])
	if total < 2 {
		return err_bad_length
	}
	return total, 1
}

// short_topic_id packs a two-character topic name into a topic id.
pub fn short_topic_id(name string) !u16 {
	if name.len != 2 {
		return err_bad_topic
	}
	return u16(name[0]) << 8 | u16(name[1])
}

// short_topic_name unpacks a topic id into its two-character topic name.
pub fn short_topic_name(id u16) string {
	return [u8(id >> 8), u8(id)].bytestr()
}
