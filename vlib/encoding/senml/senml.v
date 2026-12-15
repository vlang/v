// SenML (RFC 8428) sensor measurement codec.
//
// SenML packs a batch of sensor readings into one JSON or CBOR array. Short
// labels keep the payload small on constrained links, and base fields let a
// batch share a name prefix, unit or time, which suits CoAP and MQTT telemetry.
module senml

import encoding.base64
import encoding.cbor
import json2
import math
import strings

// err_non_finite is returned when a number cannot be represented in JSON.
pub const err_non_finite = error('senml: non-finite numbers cannot be encoded')

// Record is one SenML measurement.
pub struct Record {
pub mut:
	name string
	unit string
	// time is the measurement time in seconds, relative to base_time.
	time         f64
	update_time  f64
	value        ?f64
	string_value ?string
	bool_value   ?bool
	data_value   ?[]u8
	sum          ?f64
}

// RFC 8428 section 4.2 permits a missing value only when a sum is present.
fn (r Record) check_values() ! {
	mut count := 0
	if r.value != none { count++ }
	if r.string_value != none { count++ }
	if r.bool_value != none { count++ }
	if r.data_value != none { count++ }
	if count > 1 {
		return error('senml: record contains multiple value fields')
	}
	if count == 0 && r.sum == none {
		return error('senml: record requires a value or sum')
	}
}

// Pack is a batch of records sharing base fields.
pub struct Pack {
pub mut:
	base_name    string
	base_time    f64
	base_unit    string
	base_value   ?f64
	base_sum     ?f64
	base_version ?int
	records      []Record
}

// FieldValue is one normalised record field, shared by the JSON and CBOR paths.
type FieldValue = bool | f64 | int | string | []u8

struct Field {
	key   string
	value FieldValue
}

// record_fields flattens one record, with the base fields on the first record.
fn (p Pack) record_fields(i int, r Record) []Field {
	mut fields := []Field{}
	if i == 0 {
		if p.base_name != '' {
			fields << Field{'bn', p.base_name}
		}
		if p.base_time != 0 {
			fields << Field{'bt', p.base_time}
		}
		if p.base_unit != '' {
			fields << Field{'bu', p.base_unit}
		}
		if v := p.base_value {
			fields << Field{'bv', v}
		}
		if v := p.base_sum {
			fields << Field{'bs', v}
		}
		if v := p.base_version {
			fields << Field{'bver', v}
		}
	}
	if r.name != '' {
		fields << Field{'n', r.name}
	}
	if r.unit != '' {
		fields << Field{'u', r.unit}
	}
	if r.time != 0 {
		fields << Field{'t', r.time}
	}
	if r.update_time != 0 {
		fields << Field{'ut', r.update_time}
	}
	if v := r.value {
		fields << Field{'v', v}
	}
	if v := r.string_value {
		fields << Field{'vs', v}
	}
	if v := r.bool_value {
		fields << Field{'vb', v}
	}
	if v := r.data_value {
		fields << Field{'vd', v}
	}
	if v := r.sum {
		fields << Field{'s', v}
	}
	return fields
}

fn as_string(v FieldValue) !string {
	return match v {
		string { v }
		else { return error('senml: expected a string') }
	}
}

fn as_number(v FieldValue) !f64 {
	return match v {
		f64 { v }
		else { return error('senml: expected a number') }
	}
}

fn as_bool(v FieldValue) !bool {
	return match v {
		bool { v }
		else { return error('senml: expected a boolean') }
	}
}

// SenML uses consecutive CBOR labels from -6 through 8 (RFC 8428, Table 1).
const labels = ['bs', 'bv', 'bu', 'bt', 'bn', 'bver', 'n', 'u', 'v', 'vs', 'vb', 's', 't', 'ut',
	'vd']

fn decode_base64(s string) ![]u8 {
	if s.len % 4 == 1 || !s.bytes().all(it.is_alnum() || it == `-` || it == `_`) {
		return error('senml: invalid base64url data value')
	}
	data := base64.url_decode(s)
	if base64.url_encode(data) != s {
		return error('senml: noncanonical base64url data value')
	}
	return data
}

fn check_base(key string, index int) ! {
	if index > 0 && key.starts_with('b') {
		return error('senml: changing base fields within a pack is not supported')
	}
}

// apply_field stores one normalised field on the pack or record.
fn apply_field(key string, value FieldValue, mut p Pack, mut r Record) ! {
	match key {
		'bn' { p.base_name = as_string(value)! }
		'bt' { p.base_time = as_number(value)! }
		'bu' { p.base_unit = as_string(value)! }
		'bv' { p.base_value = as_number(value)! }
		'bs' { p.base_sum = as_number(value)! }
		'bver' {
			version := as_number(value)!
			if version < 1 || version > 10 || version != f64(int(version)) {
				return error('senml: unsupported base version')
			}
			p.base_version = int(version)
		}
		'n' { r.name = as_string(value)! }
		'u' { r.unit = as_string(value)! }
		't' { r.time = as_number(value)! }
		'ut' { r.update_time = as_number(value)! }
		'v' { r.value = as_number(value)! }
		'vs' { r.string_value = as_string(value)! }
		'vb' { r.bool_value = as_bool(value)! }
		'vd' {
			match value {
				[]u8 { r.data_value = value }
				string { r.data_value = decode_base64(value)! }
				else { return error('senml: expected a byte string') }
			}
		}
		's' { r.sum = as_number(value)! }
		else { return error('senml: unknown record field `${key}`') }
	}
}

fn json_field_value(v FieldValue) !string {
	return match v {
		f64 {
			if math.is_nan(v) || math.is_inf(v, 0) {
				return err_non_finite
			}
			v.str()
		}
		int { v.str() }
		string { json2.encode(v) }
		bool { v.str() }
		[]u8 { json2.encode(base64.url_encode(v)) }
	}
}

// encode_json serialises the pack as a SenML JSON array.
pub fn (p Pack) encode_json() !string {
	if version := p.base_version {
		if version < 1 || version > 10 {
			return error('senml: unsupported base version')
		}
	}
	mut sb := strings.new_builder(64)
	sb.write_string('[')
	for i, r in p.records {
		r.check_values()!
		if i > 0 {
			sb.write_string(',')
		}
		mut parts := []string{cap: 16}
		for f in p.record_fields(i, r) {
			parts << '"${f.key}":${json_field_value(f.value)!}'
		}
		sb.write_string('{')
		sb.write_string(parts.join(','))
		sb.write_string('}')
	}
	sb.write_string(']')
	return sb.str()
}

fn json_to_field_value(v json2.Any) !FieldValue {
	return match v {
		bool { FieldValue(v) }
		string { FieldValue(v) }
		f64 { FieldValue(v) }
		f32 { FieldValue(f64(v)) }
		i64 { FieldValue(f64(v)) }
		int { FieldValue(f64(v)) }
		i32 { FieldValue(f64(v)) }
		i16 { FieldValue(f64(v)) }
		i8 { FieldValue(f64(v)) }
		u64 { FieldValue(f64(v)) }
		u32 { FieldValue(f64(v)) }
		u16 { FieldValue(f64(v)) }
		u8 { FieldValue(f64(v)) }
		else { return error('senml: unsupported JSON value in a record') }
	}
}

// decode_json parses a SenML JSON array.
pub fn decode_json(text string) !Pack {
	objects := json2.decode[[]map[string]json2.Any](text)!
	mut p := Pack{}
	for obj in objects {
		mut r := Record{}
		for key, any in obj {
			if key !in labels {
				if key.ends_with('_') {
					return error('senml: unknown mandatory field')
				}
				continue
			}
			check_base(key, p.records.len)!
			apply_field(key, json_to_field_value(any)!, mut p, mut r)!
		}
		r.check_values()!
		p.records << r
	}
	return p
}

// field_to_cbor converts a normalised field value to a CBOR value.
fn field_to_cbor(v FieldValue) cbor.Value {
	return match v {
		f64 { cbor_number(v) }
		int {
			cbor.Value(cbor.IntNum{
				magnitude: u64(v)
			})
		}
		string {
			cbor.Value(cbor.Text{
				value: v
			})
		}
		bool {
			cbor.Value(cbor.Bool{
				value: v
			})
		}
		[]u8 {
			cbor.Value(cbor.Bytes{
				data: v
			})
		}
	}
}

// cbor_number picks the integer form when the value is integral.
fn cbor_number(n f64) cbor.Value {
	if n >= -9.2e18 && n <= 9.2e18 && n == f64(i64(n)) {
		i := i64(n)
		if i >= 0 {
			return cbor.IntNum{
				magnitude: u64(i)
			}
		}
		return cbor.IntNum{
			negative:  true
			magnitude: u64(-1 - i)
		}
	}
	return cbor.FloatNum{
		value: n
	}
}

// encode_cbor serialises the pack as a SenML CBOR array.
pub fn (p Pack) encode_cbor() ![]u8 {
	if version := p.base_version {
		if version < 1 || version > 10 {
			return error('senml: unsupported base version')
		}
	}
	mut elements := []cbor.Value{}
	for i, r in p.records {
		r.check_values()!
		mut pairs := []cbor.MapPair{}
		for f in p.record_fields(i, r) {
			pairs << cbor.MapPair{
				key:   cbor.new_int(i64(labels.index(f.key) - 6))
				value: field_to_cbor(f.value)
			}
		}
		elements << cbor.Value(cbor.Map{
			pairs: pairs
		})
	}
	return cbor.encode_value(cbor.Array{
		elements: elements
	}, cbor.EncodeOpts{})
}

fn cbor_to_field_value(v cbor.Value) !FieldValue {
	return match v {
		cbor.Text { FieldValue(v.value) }
		cbor.Bool { FieldValue(v.value) }
		cbor.Bytes { FieldValue(v.data) }
		cbor.IntNum {
			FieldValue(if v.negative { -1.0 - f64(v.magnitude) } else { f64(v.magnitude) })
		}
		cbor.FloatNum { FieldValue(v.value) }
		else { return error('senml: unsupported CBOR value in a record') }
	}
}

// decode_cbor parses a SenML CBOR array.
pub fn decode_cbor(data []u8) !Pack {
	value := cbor.decode[cbor.Value](data, cbor.DecodeOpts{})!
	arr := match value {
		cbor.Array { value }
		else { return error('senml: top-level CBOR value must be an array') }
	}
	mut p := Pack{}
	for item in arr.elements {
		record := match item {
			cbor.Map { item }
			else { return error('senml: each record must be a map') }
		}
		mut r := Record{}
		for pair in record.pairs {
			if pair.key is cbor.Text {
				if pair.key.value.ends_with('_') {
					return error('senml: unknown mandatory field')
				}
				continue
			}
			id := pair.key.as_int() or { return error('senml: invalid CBOR key') }
			if id < -6 || id > 8 {
				continue
			}
			key := labels[int(id) + 6]
			check_base(key, p.records.len)!
			if key == 'vd' && pair.value !is cbor.Bytes {
				return error('senml: expected a byte string')
			}
			apply_field(key, cbor_to_field_value(pair.value)!, mut p, mut r)!
		}
		r.check_values()!
		p.records << r
	}
	return p
}
