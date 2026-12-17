// MQTT (Message Queuing Telemetry Transport) codec and client.
//
// MQTT is the publish/subscribe messaging protocol most widely used by IoT
// devices. A broker decouples publishers from subscribers, and the small
// binary control packets keep per-message overhead low enough for constrained
// links. This module implements versions 3.1.1 and 5.0 of the OASIS
// specification: the packet codec, a client that runs over any
// `net.Connection` (TCP, TLS, or a Unix socket), and an in-memory broker.
module mqtt

import time

// default_keep_alive is the keep-alive interval used when the caller does not
// configure one.
pub const default_keep_alive = 60 * time.second

// max_remaining_length is the largest payload the MQTT variable byte integer
// can describe (4 bytes, 7 bits each).
pub const max_remaining_length = u32(268_435_455)

// ProtocolVersion selects the MQTT wire version.
pub enum ProtocolVersion {
	v3_1_1 = 4
	v5_0   = 5
}

// QoS is the delivery guarantee requested for a PUBLISH message.
pub enum QoS {
	at_most_once  = 0
	at_least_once = 1
	exactly_once  = 2
}

// PacketType is the control packet type stored in the high nibble of the
// fixed header.
pub enum PacketType {
	connect     = 1
	connack     = 2
	publish     = 3
	puback      = 4
	pubrec      = 5
	pubrel      = 6
	pubcomp     = 7
	subscribe   = 8
	suback      = 9
	unsubscribe = 10
	unsuback    = 11
	pingreq     = 12
	pingresp    = 13
	disconnect  = 14
	auth        = 15
}

// err_short_packet is returned when a packet ends before its declared fields.
pub const err_short_packet = error('mqtt: packet is shorter than its fields require')

// err_bad_remaining_length is returned for an invalid variable byte integer.
pub const err_bad_remaining_length = error('mqtt: invalid remaining length')

// err_bad_packet_type is returned for a fixed header with type 0 or an invalid
// reserved flag pattern.
pub const err_bad_packet_type = error('mqtt: invalid packet type')

// err_bad_utf8 is returned for a string that is not valid UTF-8 where the
// specification requires it.
pub const err_bad_utf8 = error('mqtt: invalid UTF-8 string')

// err_bad_property is returned for a property identifier that is unknown or
// carries the wrong value type.
pub const err_bad_property = error('mqtt: invalid property')

// err_not_connected is returned when an operation needs a live connection.
pub const err_not_connected = error('mqtt: client is not connected')

// err_closed is returned when the broker closed the connection.
pub const err_closed = error('mqtt: connection closed by peer')

// err_ack_timeout is returned when the broker does not acknowledge a packet in
// time.
pub const err_ack_timeout = error('mqtt: timed out waiting for an acknowledgement')

// Will is the last-will message that the broker publishes if the client
// disconnects without a clean DISCONNECT.
pub struct Will {
pub:
	topic   string
	payload []u8
	qos     QoS
	retain  bool
	// delay postpones the will publication (MQTT 5 only).
	delay time.Duration
}

// ConnectOptions configures the CONNECT packet sent by the client.
@[params]
pub struct ConnectOptions {
pub mut:
	client_id string
	version   ProtocolVersion = .v3_1_1
	// clean_start asks the broker to discard any previous session.
	clean_start bool          = true
	keep_alive  time.Duration = default_keep_alive
	username    string
	// password requires username for MQTT 3.1.1 (MQTT-3.1.2-22); MQTT 5 allows it alone.
	password string
	will     ?Will
	// session_expiry is the MQTT 5 session expiry interval.
	session_expiry time.Duration
	// properties carries extra MQTT 5 CONNECT properties, such as
	// receive_maximum or user_property.
	properties []Property
}
