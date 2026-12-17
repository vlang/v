module lwm2m

import encoding.base64
import math
import strconv
import time

// u32_bytes returns n in network byte order.
fn u32_bytes(n u32) []u8 {
	return [u8(n >> 24), u8(n >> 16), u8(n >> 8), u8(n)]
}

// u64_bytes returns n in network byte order.
fn u64_bytes(n u64) []u8 {
	return [u8(n >> 56), u8(n >> 48), u8(n >> 40), u8(n >> 32), u8(n >> 24), u8(n >> 16), u8(n >> 8),
		u8(n)]
}

// u32_from_bytes decodes a big-endian u32; data must be four bytes.
fn u32_from_bytes(data []u8) u32
	requires
		data.len >= 4
{
	return u32(data[0]) << 24 | u32(data[1]) << 16 | u32(data[2]) << 8 | u32(data[3])
}

// i64_bytes encodes an integer in the minimal of 1, 2, 4 or 8 bytes of two's
// complement, as LwM2M requires.
fn i64_bytes(value i64) []u8 {
	if value >= -128 && value <= 127 {
		return [u8(value)]
	}
	if value >= -32768 && value <= 32767 {
		return [u8(value >> 8), u8(value)]
	}
	if value >= -2147483648 && value <= 2147483647 {
		return [u8(value >> 24), u8(value >> 16), u8(value >> 8), u8(value)]
	}
	return [u8(value >> 56), u8(value >> 48), u8(value >> 40), u8(value >> 32), u8(value >> 24),
		u8(value >> 16), u8(value >> 8), u8(value)]
}

// i64_from_bytes decodes a 1, 2, 4 or 8 byte two's complement integer.
pub fn i64_from_bytes(data []u8) !i64 {
	match data.len {
		1 { return i64(i8(data[0])) }
		2 { return i64(i16(u16(data[0]) << 8 | u16(data[1]))) }
		4 { return i64(i32(u32_from_bytes(data))) }
		8 {
			mut raw := u64(0)
			for b in data {
				raw = raw << 8 | u64(b)
			}
			return i64(raw)
		}
		else { return err_value_length }
	}
}

// value_to_bytes encodes a resource value as TLV value bytes. A multiple
// resource has no single value: it is encoded as a Multiple Resource TLV
// entry with one child per resource instance, not through this function.
pub fn value_to_bytes(value ResourceValue) ![]u8 {
	match value {
		bool { return if value { [u8(1)] } else { [u8(0)] } }
		f32 { return u32_bytes(math.f32_bits(value)) }
		f64 { return u64_bytes(math.f64_bits(value)) }
		i64 { return i64_bytes(value) }
		MultiResource { return err_multi_value }
		ObjLink {
			return [u8(value.object_id >> 8), u8(value.object_id), u8(value.instance_id >> 8),
				u8(value.instance_id)]
		}
		string { return value.bytes() }
		time.Time { return i64_bytes(value.unix()) }
		[]u8 { return value.clone() }
	}
}

// value_from_bytes decodes TLV value bytes using the variant of hint as the
// expected type. The TLV format carries no type information, so the caller
// must know the type of the resource, as an LwM2M object model does.
pub fn value_from_bytes(data []u8, hint ResourceValue) !ResourceValue {
	match hint {
		bool {
			if data.len != 1 {
				return err_value_length
			}
			return ResourceValue(data[0] != 0)
		}
		f32 {
			if data.len != 4 {
				return err_value_length
			}
			return ResourceValue(math.f32_from_bits(u32_from_bytes(data)))
		}
		f64 {
			if data.len != 8 {
				return err_value_length
			}
			mut raw := u64(0)
			for b in data {
				raw = raw << 8 | u64(b)
			}
			return ResourceValue(math.f64_from_bits(raw))
		}
		i64 { return ResourceValue(i64_from_bytes(data)!) }
		MultiResource { return err_multi_value }
		ObjLink {
			if data.len != 4 {
				return err_value_length
			}
			return ResourceValue(ObjLink{
				object_id:   u16(data[0]) << 8 | u16(data[1])
				instance_id: u16(data[2]) << 8 | u16(data[3])
			})
		}
		string { return ResourceValue(data.bytestr()) }
		time.Time { return ResourceValue(time.unix(i64_from_bytes(data)!)) }
		[]u8 { return ResourceValue(data.clone()) }
	}
}

// value_to_text encodes a resource value in the LwM2M text format. Opaque
// values are base64 encoded and time values are Unix seconds.
pub fn value_to_text(value ResourceValue) !string {
	match value {
		bool { return if value { '1' } else { '0' } }
		f32 { return value.str() }
		f64 { return value.str() }
		i64 { return value.str() }
		MultiResource { return err_text_multi }
		ObjLink { return value.str() }
		string { return value }
		time.Time { return value.unix().str() }
		[]u8 { return base64.encode(value) }
	}
}

// text_to_value parses an LwM2M text payload using the variant of hint as the
// expected type.
pub fn text_to_value(text string, hint ResourceValue) !ResourceValue {
	match hint {
		bool {
			if text == '1' {
				return ResourceValue(true)
			}
			if text == '0' {
				return ResourceValue(false)
			}
			return err_bad_value
		}
		f32 { return ResourceValue(f32(strconv.atof64(text)!)) }
		f64 { return ResourceValue(strconv.atof64(text)!) }
		i64 { return ResourceValue(strconv.atoi64(text)!) }
		MultiResource { return err_text_multi }
		ObjLink {
			parts := text.split(':')
			if parts.len != 2 {
				return err_bad_value
			}
			object_id := strconv.atoi(parts[0])!
			instance_id := strconv.atoi(parts[1])!
			if object_id < 0 || object_id > 0xffff || instance_id < 0 || instance_id > 0xffff {
				return err_bad_value
			}
			return ResourceValue(ObjLink{
				object_id:   u16(object_id)
				instance_id: u16(instance_id)
			})
		}
		string { return ResourceValue(text) }
		time.Time { return ResourceValue(time.unix(strconv.atoi64(text)!)) }
		[]u8 { return ResourceValue(base64.decode_strict(text)!) }
	}
}

// value_equal reports whether two resource values are equal, comparing
// floats by value and multiple resource instances by id.
pub fn value_equal(a ResourceValue, b ResourceValue) bool {
	if value_type_name(a) != value_type_name(b) {
		return false
	}
	match a {
		bool {
			other := b as bool
			return a == other
		}
		f32 {
			other := b as f32
			return a == other
		}
		f64 {
			other := b as f64
			return a == other
		}
		i64 {
			other := b as i64
			return a == other
		}
		MultiResource {
			other := b as MultiResource
			if a.instances.len != other.instances.len {
				return false
			}
			for i, instance in a.instances {
				if instance.id != other.instances[i].id {
					return false
				}
				if !value_equal(instance.value, other.instances[i].value) {
					return false
				}
			}
			return true
		}
		ObjLink {
			other := b as ObjLink
			return a.object_id == other.object_id && a.instance_id == other.instance_id
		}
		string {
			other := b as string
			return a == other
		}
		time.Time {
			other := b as time.Time
			return a.unix() == other.unix()
		}
		[]u8 {
			other := b as []u8
			return a == other
		}
	}
}
