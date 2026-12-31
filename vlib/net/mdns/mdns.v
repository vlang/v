// Multicast DNS (RFC 6762) and DNS-SD (RFC 6763).
//
// mDNS is how devices discover each other on a local network without a
// server: queries and answers travel over multicast UDP, and DNS-SD names
// services as `_http._tcp.local`. The module provides the message codec, a
// responder that advertises services, and a browser that discovers them.
module mdns

import net

// default_port is the mDNS port.
pub const default_port = 5353

// multicast_group_v4 is the IPv4 mDNS group.
pub const multicast_group_v4 = '224.0.0.251'

// multicast_group_v6 is the IPv6 mDNS group.
pub const multicast_group_v6 = 'ff02::fb'

// ttl_host is the TTL of records that contain host names (A, AAAA, SRV).
pub const ttl_host = u32(120)

// ttl_other is the TTL of PTR and TXT records.
pub const ttl_other = u32(4500)

// cache_flush_bit marks a record as authoritative in a response.
pub const cache_flush_bit = u16(0x8000)

// unicast_response_bit asks for a unicast answer in a question.
pub const unicast_response_bit = u16(0x8000)

// Header flag bits.
pub const flag_response = u16(0x8000)
pub const flag_authoritative = u16(0x0400)
pub const flag_truncated = u16(0x0200)
pub const flag_recursion_desired = u16(0x0100)

// Record type numbers (a subset of the DNS registry).
pub const rtype_a = u16(1)
pub const rtype_ptr = u16(12)
pub const rtype_txt = u16(16)
pub const rtype_aaaa = u16(28)
pub const rtype_srv = u16(33)
pub const rtype_nsec = u16(47)
pub const rtype_any = u16(255)

// class_in is the Internet class, the only one mDNS uses.
pub const class_in = u16(1)

// err_short_message is returned when a message ends inside a field.
pub const err_short_message = error('mdns: message is truncated')

// err_bad_name is returned for a malformed or looping name.
pub const err_bad_name = error('mdns: invalid name')

// Question is one DNS question.
pub struct Question {
pub mut:
	name             string
	qtype            u16
	unicast_response bool
}

// Record is one DNS resource record. The rdata of records carrying names
// (PTR, SRV) is stored uncompressed, so helpers can decode it without the
// original message.
pub struct Record {
pub mut:
	name  string
	rtype u16
	cls   u16 = class_in
	ttl   u32
	data  []u8
}

// Message is one mDNS message.
pub struct Message {
pub mut:
	id          u16
	flags       u16
	questions   []Question
	answers     []Record
	authorities []Record
	additionals []Record
}

// multicast_addr_v4 returns the IPv4 mDNS group address bytes.
fn multicast_addr_v4() [4]u8 {
	return [u8(224), 0, 0, 251]!
}

// u16_bytes returns n in network byte order.
fn u16_bytes(n u16) []u8 {
	return [u8(n >> 8), u8(n)]
}

// u32_bytes returns n in network byte order.
fn u32_bytes(n u32) []u8 {
	return [u8(n >> 24), u8(n >> 16), u8(n >> 8), u8(n)]
}

fn escape_label(label string) string {
	return label.replace('\\', '\\\\').replace('.', '\\.')
}

fn unescape_label(label string) string {
	return label.replace('\\.', '.').replace('\\\\', '\\')
}

// encode_name writes length-prefixed labels. Escape literal dots and backslashes
// in a label with a backslash.
pub fn encode_name(name string) ![]u8 {
	mut out := []u8{cap: name.len + 2}
	mut i := 0
	for i < name.len && name != '.' {
		start := out.len
		out << u8(0)
		for i < name.len && name[i] != `.` {
			if name[i] == `\\` && i + 1 < name.len && name[i + 1] in [`.`, `\\`] { i++ }
			out << name[i]
			i++
		}
		length := out.len - start - 1
		if length == 0 || length > 63 {
			return error('mdns: invalid label in `${name}`')
		}
		out[start] = u8(length)
		i++
	}
	out << u8(0)
	if out.len > 255 {
		return err_bad_name
	}
	return out
}

// decode_name reads a domain name starting at offset, following compression
// pointers. It returns the name with a trailing dot and the offset just after
// the name in the original position. Literal dots and backslashes are escaped.
pub fn decode_name(data []u8, offset int) !(string, int) {
	mut labels := []string{}
	mut pos := offset
	mut next := -1
	mut jumps := 0
	mut expanded := 1 // terminating root label
	for {
		if pos < 0 || pos >= data.len {
			return err_short_message
		}
		n := int(data[pos])
		if n == 0 {
			if next < 0 {
				next = pos + 1
			}
			break
		}
		if n & 0xc0 == 0xc0 {
			if pos + 1 >= data.len {
				return err_short_message
			}
			target := int(data[pos] & 0x3f) << 8 | int(data[pos + 1])
			if next < 0 {
				next = pos + 2
			}
			jumps++
			// A pointer must point backwards; bounded jumps reject loops.
			if jumps > 64 || target >= data.len || target >= pos {
				return err_bad_name
			}
			pos = target
			continue
		}
		expanded += 1 + n
		if n & 0xc0 != 0 || n > data.len - pos - 1 || expanded > 255 {
			return err_bad_name
		}
		labels << escape_label(data[pos + 1..pos + 1 + n].bytestr())
		pos += 1 + n
	}
	return labels.join('.') + '.', next
}

// encode serialises the message without name compression, which RFC 6762
// permits.
pub fn (m Message) encode() ![]u8 {
	mut out := []u8{cap: 512}
	out << u16_bytes(m.id)
	out << u16_bytes(m.flags)
	out << u16_bytes(u16(m.questions.len))
	out << u16_bytes(u16(m.answers.len))
	out << u16_bytes(u16(m.authorities.len))
	out << u16_bytes(u16(m.additionals.len))
	for q in m.questions {
		out << encode_name(q.name)!
		out << u16_bytes(q.qtype)
		cls := if q.unicast_response { class_in | unicast_response_bit } else { class_in }
		out << u16_bytes(cls)
	}
	for records in [m.answers, m.authorities, m.additionals] {
		for r in records {
			out << encode_name(r.name)!
			out << u16_bytes(r.rtype)
			out << u16_bytes(r.cls)
			out << u32_bytes(r.ttl)
			out << u16_bytes(u16(r.data.len))
			out << r.data
		}
	}
	return out
}

// decode parses one mDNS message.
pub fn decode(data []u8) !Message {
	if data.len < 12 {
		return err_short_message
	}
	mut msg := Message{
		id:    u16(data[0]) << 8 | u16(data[1])
		flags: u16(data[2]) << 8 | u16(data[3])
	}
	counts := [
		int(u16(data[4]) << 8 | u16(data[5])),
		int(u16(data[6]) << 8 | u16(data[7])),
		int(u16(data[8]) << 8 | u16(data[9])),
		int(u16(data[10]) << 8 | u16(data[11])),
	]
	mut pos := 12
	for _ in 0 .. counts[0] {
		name, after := decode_name(data, pos)!
		pos = after
		if pos + 4 > data.len {
			return err_short_message
		}
		qtype := u16(data[pos]) << 8 | u16(data[pos + 1])
		cls := u16(data[pos + 2]) << 8 | u16(data[pos + 3])
		pos += 4
		msg.questions << Question{
			name:             name
			qtype:            qtype
			unicast_response: cls & unicast_response_bit != 0
		}
	}
	for section in 0 .. 3 {
		for _ in 0 .. counts[section + 1] {
			name, after_name := decode_name(data, pos)!
			pos = after_name
			if pos + 10 > data.len {
				return err_short_message
			}
			rtype := u16(data[pos]) << 8 | u16(data[pos + 1])
			cls := u16(data[pos + 2]) << 8 | u16(data[pos + 3])
			ttl := u32(data[pos + 4]) << 24 | u32(data[pos + 5]) << 16 | u32(data[pos + 6]) << 8 | u32(data[pos + 7])
			rdlen := int(u16(data[pos + 8]) << 8 | u16(data[pos + 9]))
			pos += 10
			if pos + rdlen > data.len {
				return err_short_message
			}
			record := Record{
				name:  name
				rtype: rtype
				cls:   cls
				ttl:   ttl
				data:  decode_rdata(data, pos, rdlen, rtype)!
			}
			pos += rdlen
			match section {
				0 { msg.answers << record }
				1 { msg.authorities << record }
				else { msg.additionals << record }
			}
		}
	}
	return msg
}

// decode_rdata expands compressed names inside PTR and SRV rdata so records
// keep their meaning when detached from the message.
fn decode_rdata(data []u8, offset int, rdlen int, rtype u16) ![]u8 {
	if rtype == rtype_ptr {
		name, next := decode_name(data, offset)!
		if next != offset + rdlen {
			return err_bad_name
		}
		return encode_name(name)!
	}
	if rtype == rtype_srv {
		if rdlen < 7 {
			return err_short_message
		}
		name, next := decode_name(data, offset + 6)!
		if next != offset + rdlen {
			return err_bad_name
		}
		mut out := data[offset..offset + 6].clone()
		out << encode_name(name)!
		return out
	}
	return data[offset..offset + rdlen].clone()
}

// ptr_record builds a shared DNS-SD PTR record without the cache-flush bit.
pub fn ptr_record(name string, target string, ttl u32) !Record {
	return Record{
		name:  name
		rtype: rtype_ptr
		cls:   class_in
		ttl:   ttl
		data:  encode_name(target)!
	}
}

// srv_record builds a SRV record.
pub fn srv_record(name string, target string, port u16, ttl u32) !Record {
	mut data := []u8{cap: 6 + target.len + 2}
	data << u16_bytes(0) // priority
	data << u16_bytes(0) // weight
	data << u16_bytes(port)
	data << encode_name(target)!
	return Record{
		name:  name
		rtype: rtype_srv
		cls:   class_in | cache_flush_bit
		ttl:   ttl
		data:  data
	}
}

// txt_record builds a TXT record from key/value entries.
pub fn txt_record(name string, entries map[string]string, ttl u32) Record {
	mut data := []u8{}
	for key, value in entries {
		entry := if value == '' { key } else { '${key}=${value}' }
		if entry.len > 255 {
			continue
		}
		data << u8(entry.len)
		data << entry.bytes()
	}
	if data.len == 0 {
		data << u8(0)
	}
	return Record{
		name:  name
		rtype: rtype_txt
		cls:   class_in | cache_flush_bit
		ttl:   ttl
		data:  data
	}
}

// a_record builds an A record from a dotted IPv4 address.
pub fn a_record(name string, address string, ttl u32) !Record {
	octets := address.split('.')
	if octets.len != 4 {
		return error('mdns: `${address}` is not an IPv4 address')
	}
	mut data := []u8{cap: 4}
	for octet in octets {
		value := octet.int()
		if octet.len == 0 || octet.len > 3 || !octet.bytes().all(it.is_digit()) || value > 255 {
			return error('mdns: `${address}` is not an IPv4 address')
		}
		data << u8(value)
	}
	return Record{
		name:  name
		rtype: rtype_a
		cls:   class_in | cache_flush_bit
		ttl:   ttl
		data:  data
	}
}

// aaaa_record builds an AAAA record from 16 address bytes.
pub fn aaaa_record(name string, address [16]u8, ttl u32) !Record {
	return Record{
		name:  name
		rtype: rtype_aaaa
		cls:   class_in | cache_flush_bit
		ttl:   ttl
		data:  address[..].clone()
	}
}

// ptr_target decodes the target of a PTR record.
pub fn (r Record) ptr_target() !string {
	if r.rtype != rtype_ptr {
		return error('mdns: record is not a PTR')
	}
	target, _ := decode_name(r.data, 0)!
	return target
}

// srv_port decodes the port of a SRV record.
pub fn (r Record) srv_port() !u16 {
	if r.rtype != rtype_srv || r.data.len < 7 {
		return error('mdns: record is not a SRV')
	}
	return u16(r.data[4]) << 8 | u16(r.data[5])
}

// srv_target decodes the target host of a SRV record.
pub fn (r Record) srv_target() !string {
	if r.rtype != rtype_srv || r.data.len < 7 {
		return error('mdns: record is not a SRV')
	}
	target, _ := decode_name(r.data, 6)!
	return target
}

// txt_entries decodes TXT key/value pairs. Entries without `=` map to an
// empty string. Strings with an empty key and repeated keys (compared ASCII
// case-insensitively, keeping the first occurrence) are ignored (RFC 6763,
// section 6.4).
pub fn (r Record) txt_entries() !map[string]string {
	if r.rtype != rtype_txt {
		return error('mdns: record is not a TXT')
	}
	mut entries := map[string]string{}
	mut seen := map[string]bool{}
	mut pos := 0
	for pos < r.data.len {
		length := int(r.data[pos])
		pos++
		if pos + length > r.data.len {
			return err_short_message
		}
		text := r.data[pos..pos + length].bytestr()
		pos += length
		if text == '' {
			continue
		}
		eq := text.index_u8(`=`)
		if eq == 0 {
			continue
		}
		key := if eq > 0 { text[..eq] } else { text }
		lower_key := key.to_lower_ascii()
		if lower_key in seen {
			continue
		}
		seen[lower_key] = true
		entries[key] = if eq > 0 { text[eq + 1..] } else { '' }
	}
	return entries
}

// a_address decodes an A record as a dotted IPv4 address.
pub fn (r Record) a_address() !string {
	if r.rtype != rtype_a || r.data.len != 4 {
		return error('mdns: record is not an A record')
	}
	return '${r.data[0]}.${r.data[1]}.${r.data[2]}.${r.data[3]}'
}

// aaaa_address decodes an AAAA record as an IPv6 address string.
pub fn (r Record) aaaa_address() !string {
	if r.rtype != rtype_aaaa || r.data.len != 16 {
		return error('mdns: record is not an AAAA record')
	}
	mut bytes := [16]u8{}
	for i in 0 .. 16 {
		bytes[i] = r.data[i]
	}
	text := net.new_ip6(0, bytes).str()
	return text.all_before_last(':').trim('[]')
}
