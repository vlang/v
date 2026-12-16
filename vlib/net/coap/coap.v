// CoAP (RFC 7252) message codec.
//
// CoAP is the constrained-device counterpart of HTTP: a compact binary
// message over UDP with confirmable messages, retransmission and
// piggybacked responses. This module provides the message codec plus a
// client and server; block-wise transfer and observe use the same options.
module coap

// coap_version is the only CoAP version.
pub const coap_version = u8(1)

// MessageType is the two-bit type of a CoAP message.
pub enum MessageType {
	con = 0 // confirmable
	non = 1 // non-confirmable
	ack = 2 // acknowledgement
	rst = 3 // reset
}

// Option numbers from RFC 7252 and its extensions.
pub const opt_if_match = u16(1)
pub const opt_uri_host = u16(3)
pub const opt_etag = u16(4)
pub const opt_if_none_match = u16(5)
pub const opt_observe = u16(6)
pub const opt_uri_port = u16(7)
pub const opt_location_path = u16(8)
pub const opt_uri_path = u16(11)
pub const opt_content_format = u16(12)
pub const opt_max_age = u16(14)
pub const opt_uri_query = u16(15)
pub const opt_accept = u16(17)
pub const opt_location_query = u16(20)
pub const opt_block2 = u16(23)
pub const opt_block1 = u16(27)
pub const opt_size2 = u16(28)
pub const opt_proxy_uri = u16(35)
pub const opt_proxy_scheme = u16(39)
pub const opt_size1 = u16(60)

// Content-Format registry values used by IoT payloads.
pub const format_text_plain = u16(0)
pub const format_application_link_format = u16(40)
pub const format_application_xml = u16(41)
pub const format_application_octet_stream = u16(42)
pub const format_application_json = u16(50)
pub const format_application_cbor = u16(60)
pub const format_application_senml_json = u16(110)
pub const format_application_senml_cbor = u16(112)

// Request method codes.
pub const code_empty = u8(0)
pub const code_get = u8(1)
pub const code_post = u8(2)
pub const code_put = u8(3)
pub const code_delete = u8(4)

// Common response codes.
pub const code_created = u8(65) // 2.01
pub const code_deleted = u8(66) // 2.02
pub const code_valid = u8(67) // 2.03
pub const code_changed = u8(68) // 2.04
pub const code_content = u8(69) // 2.05
pub const code_continue = u8(95) // 2.31
pub const code_bad_request = u8(128) // 4.00
pub const code_unauthorized = u8(129) // 4.01
pub const code_bad_option = u8(130) // 4.02
pub const code_forbidden = u8(131) // 4.03
pub const code_not_found = u8(132) // 4.04
pub const code_method_not_allowed = u8(133) // 4.05
pub const code_not_acceptable = u8(134) // 4.06
pub const code_request_entity_incomplete = u8(136) // 4.08
pub const code_precondition_failed = u8(140) // 4.12
pub const code_request_entity_too_large = u8(141) // 4.13
pub const code_unsupported_content_format = u8(143) // 4.15
pub const code_internal_server_error = u8(160) // 5.00
pub const code_not_implemented = u8(161) // 5.01
pub const code_bad_gateway = u8(162) // 5.02
pub const code_service_unavailable = u8(163) // 5.03
pub const code_gateway_timeout = u8(164) // 5.04
pub const code_proxying_not_supported = u8(165) // 5.05

// err_short_message is returned for a message shorter than its header.
pub const err_short_message = error('coap: message is shorter than its header')

// err_bad_version is returned for a message that is not CoAP version 1.
pub const err_bad_version = error('coap: unsupported version')

// err_bad_token_length is returned for a token longer than 8 bytes.
pub const err_bad_token_length = error('coap: token is longer than 8 bytes')

// err_bad_option is returned for a reserved option nibble or an unsorted option list.
pub const err_bad_option = error('coap: invalid option')

// err_empty_payload_marker is returned for a payload marker with no payload.
pub const err_empty_payload_marker = error('coap: payload marker without payload')

// err_no_response is returned when a peer does not answer.
pub const err_no_response = error('coap: no response from peer')

// err_reset is returned when a peer resets the exchange.
pub const err_reset = error('coap: exchange was reset by peer')

// err_bad_block is returned for a Block1/Block2 option with the reserved size exponent.
pub const err_bad_block = error('coap: invalid block option')

// err_block_oversize is returned when a block-wise transfer would exceed its size limit.
pub const err_block_oversize = error('coap: block-wise transfer exceeds the maximum payload size')

// err_block_mismatch is returned when a peer answers with an unexpected block number.
pub const err_block_mismatch = error('coap: unexpected block number')

// err_no_observe is returned when a server refuses an observe registration.
pub const err_no_observe = error('coap: observe registration was not accepted')

// Option is one CoAP option.
pub struct Option {
pub:
	number u16
	value  []u8
}

// Message is one CoAP message: header, token, options and payload.
pub struct Message {
pub mut:
	msg_type MessageType = .con
	// code packs the class and detail, as in `make_code(2, 5)` for 2.05.
	code       u8
	message_id u16
	token      []u8
	options    []Option
	payload    []u8
}

// make_code packs a class and detail into a code byte.
pub fn make_code(class u8, detail u8) u8 {
	return (class & 0x07) << 5 | (detail & 0x1f)
}

// code_class returns the class of a code, 0 for requests and 2, 4 or 5 for responses.
pub fn code_class(code u8) u8 {
	return code >> 5
}

// code_detail returns the detail of a code.
pub fn code_detail(code u8) u8 {
	return code & 0x1f
}

// code_string renders a code as `c.dd`, for example `2.05`.
pub fn code_string(code u8) string {
	return '${code_class(code)}.${int(code_detail(code)):02d}'
}

// is_request reports whether code is a request method.
pub fn is_request(code u8) bool {
	return code >= 1 && code <= 31
}

// is_response reports whether code is a response code.
pub fn is_response(code u8) bool {
	return code_class(code) in [2, 4, 5]
}

// u16_bytes returns n in network byte order.
fn u16_bytes(n u16) []u8 {
	return [u8(n >> 8), u8(n)]
}

// uint_option encodes an unsigned integer option in the minimal number of
// bytes, as CoAP requires.
pub fn uint_option(number u16, value u32) Option {
	mut bytes := []u8{}
	if value > 0xffffff {
		bytes << u8(value >> 24)
	}
	if value > 0xffff {
		bytes << u8(value >> 16)
	}
	if value > 0xff {
		bytes << u8(value >> 8)
	}
	if value > 0 || bytes.len > 0 {
		bytes << u8(value)
	}
	return Option{
		number: number
		value:  bytes
	}
}

// option_uint decodes an unsigned integer option.
pub fn option_uint(opt Option) u32 {
	mut value := u32(0)
	for b in opt.value {
		value = value << 8 | u32(b)
	}
	return value
}

// string_option encodes a text option value.
pub fn string_option(number u16, value string) Option {
	return Option{
		number: number
		value:  value.bytes()
	}
}

// uri_path_options splits a path into Uri-Path options.
pub fn uri_path_options(path string) []Option {
	mut options := []Option{}
	for part in path.trim('/').split('/') {
		if part != '' {
			options << string_option(opt_uri_path, part)
		}
	}
	return options
}

// uri_path returns the Uri-Path options joined as a path.
pub fn (m Message) uri_path() string {
	mut parts := []string{}
	for opt in m.options {
		if opt.number == opt_uri_path {
			parts << opt.value.bytestr()
		}
	}
	return '/' + parts.join('/')
}

// option returns the first option with the given number.
pub fn (m Message) option(number u16) ?Option {
	for opt in m.options {
		if opt.number == number {
			return opt
		}
	}
	return none
}

// set_option replaces every option with the same number and keeps the list
// sorted, so the message stays encodable.
pub fn (mut m Message) set_option(opt Option) {
	mut options := []Option{}
	mut inserted := false
	for o in m.options {
		if o.number == opt.number {
			if !inserted {
				options << opt
				inserted = true
			}
			continue
		}
		if !inserted && o.number > opt.number {
			options << opt
			inserted = true
		}
		options << o
	}
	if !inserted {
		options << opt
	}
	m.options = options
}

// remove_option removes every option with the given number.
pub fn (mut m Message) remove_option(number u16) {
	m.options = m.options.filter(it.number != number)
}

// content_format returns the Content-Format option, if present.
pub fn (m Message) content_format() ?u16 {
	opt := m.option(opt_content_format) or { return none }
	return u16(option_uint(opt))
}

// option_nibble encodes one option delta or length nibble and its extension.
fn option_nibble(n int) (u8, []u8) {
	if n < 13 {
		return u8(n), []u8{}
	}
	if n < 269 {
		return u8(13), [u8(n - 13)]
	}
	return u8(14), u16_bytes(u16(n - 269))
}

// encode serialises the message. Options must be in ascending number order.
pub fn (m Message) encode() ![]u8 {
	if (m.code == code_empty && (m.token.len != 0 || m.options.len != 0 || m.payload.len != 0))
		|| (m.msg_type == .rst && m.code != code_empty) {
		return error('coap: malformed empty message or reset')
	}
	if m.token.len > 8 {
		return err_bad_token_length
	}
	mut out := []u8{cap: 4 + m.token.len + m.payload.len + m.options.len * 4}
	out << coap_version << 6 | (u8(m.msg_type) & 0x03) << 4 | u8(m.token.len & 0x0f)
	out << m.code
	out << u16_bytes(m.message_id)
	out << m.token
	mut last := u16(0)
	for opt in m.options {
		if opt.number < last || opt.value.len > 269 + 0xffff {
			return err_bad_option
		}
		delta := int(opt.number - last)
		last = opt.number
		delta_nibble, delta_ext := option_nibble(delta)
		length_nibble, length_ext := option_nibble(opt.value.len)
		out << (delta_nibble << 4) | length_nibble
		out << delta_ext
		out << length_ext
		out << opt.value
	}
	if m.payload.len > 0 {
		out << 0xff
		out << m.payload
	}
	return out
}

// decode parses one CoAP message.
pub fn decode(data []u8) !Message {
	if data.len < 4 {
		return err_short_message
	}
	version := data[0] >> 6
	if version != coap_version {
		return err_bad_version
	}
	msg_type_int := (data[0] >> 4) & 0x03
	msg_type := match msg_type_int {
		0 { MessageType.con }
		1 { MessageType.non }
		2 { MessageType.ack }
		else { MessageType.rst }
	}
	token_len := int(data[0] & 0x0f)
	if (data[1] == code_empty && (token_len != 0 || data.len != 4))
		|| (msg_type == .rst && data[1] != code_empty) {
		return error('coap: malformed empty message or reset')
	}
	if token_len > 8 {
		return err_bad_token_length
	}
	if data.len < 4 + token_len {
		return err_short_message
	}
	mut pos := 4
	mut message := Message{
		msg_type:   msg_type
		code:       data[1]
		message_id: u16(data[2]) << 8 | u16(data[3])
		token:      data[pos..pos + token_len].clone()
	}
	pos += token_len
	mut option_number := u16(0)
	for pos < data.len {
		header := data[pos]
		if header == 0xff {
			pos++
			if pos >= data.len {
				return err_empty_payload_marker
			}
			message.payload = data[pos..].clone()
			return message
		}
		delta_nibble := int(header >> 4)
		length_nibble := int(header & 0x0f)
		if delta_nibble == 15 || length_nibble == 15 {
			return err_bad_option
		}
		pos++
		delta, after_delta := decode_option_ext(data, pos, delta_nibble)!
		pos = after_delta
		length, after_length := decode_option_ext(data, pos, length_nibble)!
		pos = after_length
		if delta > 0xffff - int(option_number) {
			return err_bad_option
		}
		option_number += u16(delta)
		if length > data.len - pos {
			return err_short_message
		}
		message.options << Option{
			number: option_number
			value:  data[pos..pos + length].clone()
		}
		pos += length
	}
	return message
}

fn decode_option_ext(data []u8, pos int, nibble int) !(int, int) {
	if nibble < 13 {
		return nibble, pos
	}
	if nibble == 13 {
		if pos >= data.len {
			return err_short_message
		}
		return 13 + int(data[pos]), pos + 1
	}
	if nibble == 14 {
		if pos + 2 > data.len {
			return err_short_message
		}
		return 269 + int(u16(data[pos]) << 8 | u16(data[pos + 1])), pos + 2
	}
	return err_bad_option
}
