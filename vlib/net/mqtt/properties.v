module mqtt

// PropertyIdentifier names the MQTT 5 property keys. Their numeric values are
// the wire identifiers.
pub enum PropertyIdentifier {
	payload_format_indicator          = 1
	message_expiry_interval           = 2
	content_type                      = 3
	response_topic                    = 8
	correlation_data                  = 9
	subscription_identifier           = 11
	session_expiry_interval           = 17
	assigned_client_id                = 18
	server_keep_alive                 = 19
	authentication_method             = 21
	authentication_data               = 22
	request_problem_info              = 23
	will_delay_interval               = 24
	request_response_info             = 25
	response_information              = 26
	server_reference                  = 28
	reason_string                     = 31
	receive_maximum                   = 33
	topic_alias_maximum               = 34
	topic_alias                       = 35
	maximum_qos                       = 36
	retain_available                  = 37
	user_property                     = 38
	maximum_packet_size               = 39
	wildcard_subscription_available   = 40
	subscription_identifier_available = 41
	shared_subscription_available     = 42
}

// Pair is a name/value pair, used by the MQTT 5 user property.
pub struct Pair {
pub:
	key   string
	value string
}

// PropertyValue is the typed value of one property. The identifier determines
// the concrete type, so the same `u32` carries both four-byte fields and the
// varint-encoded subscription identifier.
pub type PropertyValue = Pair | string | u16 | u32 | u8

// Property is one MQTT 5 property. Properties repeat (user properties and
// subscription identifiers especially), so packets carry a list of them.
pub struct Property {
pub:
	id    PropertyIdentifier
	value PropertyValue
}

// property_wire_type returns how a property value is encoded on the wire.
fn property_wire_type(id PropertyIdentifier) !string {
	return match id {
		.payload_format_indicator, .request_problem_info, .request_response_info,
		.maximum_qos, .retain_available, .wildcard_subscription_available,
		.subscription_identifier_available, .shared_subscription_available {
			'byte'
		}
		.server_keep_alive, .receive_maximum, .topic_alias_maximum, .topic_alias { 'u16' }
		.message_expiry_interval, .session_expiry_interval, .will_delay_interval,
		.maximum_packet_size {
			'u32'
		}
		.subscription_identifier { 'varint' }
		.content_type, .response_topic, .assigned_client_id, .authentication_method,
		.response_information, .server_reference, .reason_string {
			'utf8'
		}
		.correlation_data, .authentication_data { 'binary' }
		.user_property { 'pair' }
	}
}

// property_identifier validates a property identifier read from the wire.
fn property_identifier(n u32) !PropertyIdentifier {
	return match n {
		1 { PropertyIdentifier.payload_format_indicator }
		2 { .message_expiry_interval }
		3 { .content_type }
		8 { .response_topic }
		9 { .correlation_data }
		11 { .subscription_identifier }
		17 { .session_expiry_interval }
		18 { .assigned_client_id }
		19 { .server_keep_alive }
		21 { .authentication_method }
		22 { .authentication_data }
		23 { .request_problem_info }
		24 { .will_delay_interval }
		25 { .request_response_info }
		26 { .response_information }
		28 { .server_reference }
		31 { .reason_string }
		33 { .receive_maximum }
		34 { .topic_alias_maximum }
		35 { .topic_alias }
		36 { .maximum_qos }
		37 { .retain_available }
		38 { .user_property }
		39 { .maximum_packet_size }
		40 { .wildcard_subscription_available }
		41 { .subscription_identifier_available }
		42 { .shared_subscription_available }
		else { return err_bad_property }
	}
}

// encode_properties writes a property list with its varint length prefix.
pub fn encode_properties(props []Property) ![]u8 {
	mut body := []u8{}
	for p in props {
		body << encode_variable_int(u32(int(p.id)))
		val := p.value
		wire := property_wire_type(p.id)!
		match wire {
			'byte' {
				if val !is u8 { return err_bad_property }
				body << val
			}
			'u16' {
				if val !is u16 { return err_bad_property }
				body << u16_bytes(val)
			}
			'u32', 'varint' {
				if val !is u32 { return err_bad_property }
				if wire == 'varint' {
					if val == 0 || val > max_remaining_length { return err_bad_property }
					body << encode_variable_int(val)
				} else {
					body << u32_bytes(val)
				}
			}
			'utf8', 'binary' {
				if val !is string { return err_bad_property }
				if wire == 'utf8' {
					body << encode_utf8_string(val)!
				} else {
					body << encode_binary(val)!
				}
			}
			'pair' {
				if val !is Pair { return err_bad_property }
				body << encode_utf8_string(val.key)!
				body << encode_utf8_string(val.value)!
			}
			else {
				return err_bad_property
			}
		}
	}
	mut out := encode_variable_int(u32(body.len))
	out << body
	return out
}

// decode_properties reads a length-prefixed property block.
pub fn decode_properties(mut r PacketReader) ![]Property {
	length := r.read_variable_int()!
	end := r.pos + int(length)
	if end > r.data.len {
		return err_short_packet
	}
	mut props := []Property{}
	for r.pos < end {
		id := property_identifier(r.read_variable_int()!)!
		wire := property_wire_type(id)!
		value := match wire {
			'byte' { PropertyValue(r.read_u8()!) }
			'u16' { PropertyValue(r.read_u16()!) }
			'u32' { PropertyValue(r.read_u32()!) }
			'varint' { PropertyValue(r.read_variable_int()!) }
			'utf8' { PropertyValue(r.read_string()!) }
			'binary' { PropertyValue(r.read_binary()!) }
			'pair' {
				PropertyValue(Pair{
					key:   r.read_string()!
					value: r.read_string()!
				})
			}
			else { return err_bad_property }
		}
		props << Property{
			id:    id
			value: value
		}
	}
	if r.pos != end {
		return err_short_packet
	}
	return props
}

// user_property returns a `user_property` entry, the application-defined key
// and value pair MQTT 5 brokers pass through untouched.
pub fn user_property(key string, value string) Property {
	return Property{
		id:    .user_property
		value: PropertyValue(Pair{
			key:   key
			value: value
		})
	}
}

// session_expiry_property returns a session expiry interval property.
pub fn session_expiry_property(seconds u32) Property {
	return Property{
		id:    .session_expiry_interval
		value: PropertyValue(seconds)
	}
}

// subscription_identifier_property returns a subscription identifier property.
pub fn subscription_identifier_property(id u32) Property {
	return Property{
		id:    .subscription_identifier
		value: PropertyValue(id)
	}
}
