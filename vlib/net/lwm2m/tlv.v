module lwm2m

// TlvType is the type of a TLV entry, the two high bits of its header byte.
pub enum TlvType {
	object_instance     = 0
	resource_instance   = 1
	multiple_resource   = 2
	resource_with_value = 3
}

// TlvEntry is one entry of a TLV payload. Resource entries carry their value
// bytes; Object Instance and Multiple Resource entries carry the decoded
// nested entries in children instead.
pub struct TlvEntry {
pub:
	typ      TlvType
	id       u16
	value    []u8
	children []TlvEntry
}

// is_aggregate reports whether entries of this type hold nested entries.
pub fn (typ TlvType) is_aggregate() bool {
	return typ == .object_instance || typ == .multiple_resource
}

// tlv_type_from_int converts the two type bits of a header byte.
fn tlv_type_from_int(n int) TlvType {
	return match n {
		0 { TlvType.object_instance }
		1 { TlvType.resource_instance }
		2 { TlvType.multiple_resource }
		else { TlvType.resource_with_value }
	}
}

// tlv_length returns the length bits of a TLV header and the extension bytes
// for a value length. The header keeps the inline length in bits 2-0 and the
// length type in bits 4-3: 0 inline, 1 one byte, 2 two bytes, 3 three bytes.
fn tlv_length(length int) (u8, []u8) {
	if length < 8 {
		return u8(length), []u8{}
	}
	if length <= 0xff {
		return u8(0x08), [u8(length)]
	}
	if length <= 0xffff {
		return u8(0x10), [u8(length >> 8), u8(length)]
	}
	return u8(0x18), [u8(length >> 16), u8(length >> 8), u8(length)]
}

// encode_tlv serialises TLV entries. Aggregate entries encode their children;
// resource entries encode their value.
pub fn encode_tlv(entries []TlvEntry) []u8 {
	mut out := []u8{}
	for entry in entries {
		out << encode_tlv_entry(entry)
	}
	return out
}

// encode_tlv_entry serialises one TLV entry. Values longer than 24 bits of
// length, the largest length the format has, are not representable and encode
// as nothing.
fn encode_tlv_entry(entry TlvEntry) []u8 {
	payload := if entry.typ.is_aggregate() { encode_tlv(entry.children) } else { entry.value }
	if payload.len > 0xffffff {
		return []u8{}
	}
	mut header := u8(int(entry.typ) << 6)
	mut id_bytes := []u8{}
	if entry.id > 0xff {
		header |= 0x20
		id_bytes = [u8(entry.id >> 8), u8(entry.id)]
	} else {
		id_bytes = [u8(entry.id)]
	}
	length_type, length_bytes := tlv_length(payload.len)
	header |= length_type
	mut out := []u8{cap: 1 + id_bytes.len + length_bytes.len + payload.len}
	out << header
	out << id_bytes
	out << length_bytes
	out << payload
	return out
}

// decode_tlv parses a TLV payload. Object Instance and Multiple Resource
// entries are decoded recursively into children; resource entries keep their
// raw value bytes.
pub fn decode_tlv(data []u8) ![]TlvEntry {
	mut entries := []TlvEntry{}
	mut pos := 0
	for pos < data.len {
		entry, next := decode_tlv_entry(data, pos)!
		entries << entry
		pos = next
	}
	return entries
}

// decode_tlv_entry parses one TLV entry starting at start and returns it with
// the offset just past it.
fn decode_tlv_entry(data []u8, start int) !(TlvEntry, int) {
	if start >= data.len {
		return err_tlv_truncated
	}
	header := data[start]
	typ := tlv_type_from_int(int(header >> 6))
	mut pos := start + 1
	id_length := if header & 0x20 != 0 { 2 } else { 1 }
	if pos + id_length > data.len {
		return err_tlv_truncated
	}
	mut id := u16(data[pos])
	if id_length == 2 {
		id = u16(data[pos]) << 8 | u16(data[pos + 1])
	}
	pos += id_length
	length_type := int(header & 0x18) >> 3
	mut length := int(header & 0x07)
	if length_type > 0 {
		if pos + length_type > data.len {
			return err_tlv_truncated
		}
		mut value := u32(0)
		for i in 0 .. length_type {
			value = value << 8 | u32(data[pos + i])
		}
		length = int(value)
		pos += length_type
	}
	if pos + length > data.len {
		return err_tlv_truncated
	}
	raw := data[pos..pos + length].clone()
	mut entry := TlvEntry{
		typ:   typ
		id:    id
		value: raw
	}
	if typ.is_aggregate() {
		entry = TlvEntry{
			typ:      typ
			id:       id
			children: decode_tlv(raw)!
		}
	}
	return entry, pos + length
}
