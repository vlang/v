module dwarf

import encoding.binary
import encoding.leb128

// decode_u64_checked decodes a ULEB128 and rejects truncated or overflowing inputs.
fn decode_u64_checked(b []u8) !(u64, int) {
	v, n := leb128.decode_u64(b)
	if n <= 0 {
		if n == 0 {
			return error('dwarf: truncated LEB128')
		}
		return error('dwarf: overflowing LEB128')
	}
	return v, n
}

// decode_i64_checked decodes an SLEB128 and rejects truncated or overflowing inputs.
fn decode_i64_checked(b []u8) !(i64, int) {
	v, n := leb128.decode_i64(b)
	if n <= 0 {
		if n == 0 {
			return error('dwarf: truncated LEB128')
		}
		return error('dwarf: overflowing LEB128')
	}
	return v, n
}

// Supported DWARF versions.
pub const version2 = u16(2)
pub const version3 = u16(3)
pub const version4 = u16(4)
pub const version5 = u16(5)

// DWARF v5 full and partial compilation unit types (DWARF5 section 7.3.2).
// Other unit types (skeleton, split, type units) need .dwo sections and
// are rejected by this milestone.
pub const unit_type_compile = u8(0x01)
pub const unit_type_partial = u8(0x03)

// Common tag values (DWARF section 7.5.3).
pub const tag_compile_unit = u64(0x11)
pub const tag_subprogram = u64(0x2e)
pub const tag_variable = u64(0x34)
pub const tag_base_type = u64(0x24)

// Common attribute values (DWARF section 7.5.4).
pub const at_name = u64(0x03)
pub const at_producer = u64(0x25)
pub const at_comp_dir = u64(0x1b)
pub const at_low_pc = u64(0x11)
pub const at_high_pc = u64(0x12)
pub const at_stmt_list = u64(0x10)

// Classic form values, DWARF versions 2-4 (DWARF section 7.5.5).
// DWARF v5 indexed forms (addrx, strx, ...) are reported as
// unsupported by this milestone rather than guessed at.
pub const form_addr = u64(0x01)
pub const form_block2 = u64(0x03)
pub const form_block4 = u64(0x04)
pub const form_data2 = u64(0x05)
pub const form_data4 = u64(0x06)
pub const form_data8 = u64(0x07)
pub const form_string = u64(0x08)
pub const form_block = u64(0x09)
pub const form_block1 = u64(0x0a)
pub const form_data1 = u64(0x0b)
pub const form_flag = u64(0x0c)
pub const form_sdata = u64(0x0d)
pub const form_strp = u64(0x0e)
pub const form_udata = u64(0x0f)
pub const form_ref_addr = u64(0x10)
pub const form_ref1 = u64(0x11)
pub const form_ref2 = u64(0x12)
pub const form_ref4 = u64(0x13)
pub const form_ref8 = u64(0x14)
pub const form_ref_udata = u64(0x15)
pub const form_indirect = u64(0x16)
pub const form_sec_offset = u64(0x17)
pub const form_exprloc = u64(0x18)
pub const form_flag_present = u64(0x19)
pub const form_ref_sig8 = u64(0x20)

// form_implicit_const is DW_FORM_implicit_const (DWARF5 section 7.5.6): the
// value is a SLEB128 stored in .debug_abbrev and takes no .debug_info bytes.
pub const form_implicit_const = u64(0x21)

// AttrValue is a decoded attribute value.
pub type AttrValue = []u8 | bool | i64 | string | u64

// Attr is a single decoded attribute.
pub struct Attr {
pub:
	name u64
	// form is the form declared by the abbreviation; effective_form is the
	// form actually used to decode the value (resolved for DW_FORM_indirect).
	form           u64
	effective_form u64
	value          AttrValue
}

// Die is a debugging information entry with decoded attributes and children.
pub struct Die {
pub:
	tag          u64
	has_children bool
	attrs        []Attr
	children     []Die
}

// attr returns the first attribute with the given name, if any.
pub fn (d Die) attr(name u64) ?Attr {
	for a in d.attrs {
		if a.name == name {
			return a
		}
	}
	return none
}

// string_attr returns the string value of a string-valued attribute.
pub fn (d Die) string_attr(name u64) ?string {
	a := d.attr(name) or { return none }
	return match a.value {
		string { a.value }
		else { none }
	}
}

// AbbrevDecl is one entry of an abbreviation table.
pub struct AbbrevDecl {
pub:
	code         u64
	tag          u64
	has_children bool
	attrs        []AbbrevAttr
}

// AbbrevAttr pairs an attribute name with its form. For
// DW_FORM_implicit_const, implicit_const holds the value from the abbrev.
pub struct AbbrevAttr {
pub:
	name           u64
	form           u64
	implicit_const i64
}

// Unit is one compilation unit from .debug_info.
pub struct Unit {
pub:
	version       u16
	addr_size     u8
	abbrev_offset u32
	dies          []Die
}

// die_by_tag returns the first top-level DIE with the given tag, if any.
pub fn (u Unit) die_by_tag(tag u64) ?Die {
	for d in u.dies {
		if d.tag == tag {
			return d
		}
	}
	return none
}

// parse_info parses .debug_info section bytes using the .debug_abbrev
// section bytes, returning one Unit per compilation unit.
// Only 32-bit DWARF32 length headers and versions 2-5 are supported.
pub fn parse_info(info []u8, abbrev []u8) ![]Unit {
	mut units := []Unit{}
	mut pos := 0
	for pos < info.len {
		if info.len - pos < 4 {
			return error('dwarf: truncated unit length')
		}
		unit_len := binary.little_endian_u32(info[pos..pos + 4])
		if unit_len == 0xffffffff {
			return error('dwarf: 64-bit DWARF is not supported')
		}
		if unit_len == 0 {
			break
		}
		if u64(unit_len) > u64(info.len - pos - 4) {
			return error('dwarf: truncated unit')
		}
		start := pos + 4
		end := start + int(unit_len)
		u := parse_unit(info[start..end], abbrev)!
		units << u
		pos = end
	}
	return units
}

fn parse_unit(data []u8, abbrev []u8) !Unit {
	if data.len < 4 {
		return error('dwarf: truncated unit header')
	}
	version := binary.little_endian_u16(data[0..2])
	if version < 2 || version > 5 {
		return error('dwarf: unsupported version ${version}')
	}
	// DWARF v5 units carry unit_type and address size up front.
	if version == 5 {
		if data.len < 8 {
			return error('dwarf: truncated v5 unit header')
		}
		if data[2] != unit_type_compile && data[2] != unit_type_partial {
			return error('dwarf: unsupported v5 unit type ${data[2]}')
		}
		addr_size := data[3]
		if addr_size != 4 && addr_size != 8 {
			return error('dwarf: unsupported address size ${addr_size}')
		}
		abbrev_offset := binary.little_endian_u32(data[4..8])
		if u64(abbrev_offset) > u64(abbrev.len) {
			return error('dwarf: abbrev offset out of range')
		}
		decls := parse_abbrev_table(abbrev, int(abbrev_offset))!
		mut dies := []Die{}
		mut dpos := 8
		for dpos < data.len {
			die, next := parse_die(data, dpos, decls, addr_size, version)!
			dpos = next
			if die.tag == 0 {
				break
			}
			dies << die
		}
		return Unit{ version: version, addr_size: addr_size, abbrev_offset: abbrev_offset, dies: dies }
	}
	if data.len < 7 {
		return error('dwarf: truncated unit header')
	}
	abbrev_offset := binary.little_endian_u32(data[2..6])
	if u64(abbrev_offset) > u64(abbrev.len) {
		return error('dwarf: abbrev offset out of range')
	}
	addr_size := data[6]
	if addr_size != 4 && addr_size != 8 {
		return error('dwarf: unsupported address size ${addr_size}')
	}
	decls := parse_abbrev_table(abbrev, int(abbrev_offset))!
	mut dies := []Die{}
	mut dpos := 7
	for dpos < data.len {
		die, next := parse_die(data, dpos, decls, addr_size, version)!
		dpos = next
		if die.tag == 0 {
			break
		}
		dies << die
	}
	return Unit{ version: version, addr_size: addr_size, abbrev_offset: abbrev_offset, dies: dies }
}

// parse_abbrev_table parses one table from .debug_abbrev at `offset`.
pub fn parse_abbrev_table(abbrev []u8, offset int) !map[u64]AbbrevDecl {
	if offset < 0 || offset > abbrev.len {
		return error('dwarf: abbrev offset out of range')
	}
	mut decls := map[u64]AbbrevDecl{}
	mut pos := offset
	for {
		if pos >= abbrev.len {
			return error('dwarf: truncated abbrev table')
		}
		code, n := decode_u64_checked(abbrev[pos..])!
		pos += n
		if code == 0 {
			break
		}
		if pos >= abbrev.len {
			return error('dwarf: truncated abbrev decl')
		}
		tag, n2 := decode_u64_checked(abbrev[pos..])!
		pos += n2
		if pos >= abbrev.len {
			return error('dwarf: truncated abbrev decl')
		}
		has_children := abbrev[pos] != 0
		pos++
		mut attrs := []AbbrevAttr{}
		for {
			if pos >= abbrev.len {
				return error('dwarf: truncated abbrev attrs')
			}
			name, n3 := decode_u64_checked(abbrev[pos..])!
			pos += n3
			if pos >= abbrev.len {
				return error('dwarf: truncated abbrev attrs')
			}
			form, n4 := decode_u64_checked(abbrev[pos..])!
			pos += n4
			if name == 0 && form == 0 {
				break
			}
			mut implicit_const := i64(0)
			if form == form_implicit_const {
				// DWARF5 section 7.5.3: the constant follows the form in the abbrev.
				if pos >= abbrev.len {
					return error('dwarf: truncated implicit_const')
				}
				c, n5 := decode_i64_checked(abbrev[pos..])!
				pos += n5
				implicit_const = c
			}
			attrs << AbbrevAttr{
				name:           name
				form:           form
				implicit_const: implicit_const
			}
		}
		decls[code] = AbbrevDecl{ code: code, tag: tag, has_children: has_children, attrs: attrs }
	}
	return decls
}

fn parse_die(data []u8, pos int, decls map[u64]AbbrevDecl, addr_size u8, version u16) !(Die, int) {
	if pos >= data.len {
		return error('dwarf: DIE past end of unit')
	}
	code, n := decode_u64_checked(data[pos..])!
	mut cur := pos + n
	if code == 0 {
		return Die{}, cur
	}
	decl := decls[code] or { return error('dwarf: unknown abbrev code ${code}') }
	mut attrs := []Attr{}
	for aa in decl.attrs {
		if aa.form == form_implicit_const {
			attrs << Attr{
				name:           aa.name
				form:           aa.form
				effective_form: aa.form
				value:          AttrValue(aa.implicit_const)
			}
			continue
		}
		effective_form := attr_effective_form(data, cur, aa.form)
		val, next := parse_attr_value(data, cur, aa.form, addr_size, version)!
		attrs << Attr{
			name:           aa.name
			form:           aa.form
			effective_form: effective_form
			value:          val
		}
		cur = next
	}
	mut children := []Die{}
	if decl.has_children {
		for cur < data.len {
			child, next := parse_die(data, cur, decls, addr_size, version)!
			cur = next
			if child.tag == 0 {
				break
			}
			children << child
		}
	}
	return Die{ tag: decl.tag, has_children: decl.has_children, attrs: attrs, children: children }, cur
}

// attr_effective_form reports the form a value is decoded with: the form
// named by the abbreviation, or the resolved form for DW_FORM_indirect.
// A malformed indirect form is left for parse_attr_value to reject.
fn attr_effective_form(data []u8, pos int, form u64) u64 {
	if form != form_indirect || pos >= data.len {
		return form
	}
	resolved, _ := decode_u64_checked(data[pos..]) or { return form }
	if resolved == form_indirect {
		return form
	}
	return resolved
}

fn parse_attr_value(data []u8, pos int, form u64, addr_size u8, version u16) !(AttrValue, int) {
	if pos > data.len {
		return error('dwarf: attribute past end of unit')
	}
	tail := data[pos..]
	match form {
		form_flag_present {
			return AttrValue(true), pos
		}
		form_flag, form_data1, form_ref1 {
			if tail.len < 1 {
				return error('dwarf: truncated 1-byte form')
			}
			if form == form_flag {
				return AttrValue(tail[0] != 0), pos + 1
			}
			return AttrValue(u64(tail[0])), pos + 1
		}
		form_data2, form_ref2 {
			if tail.len < 2 {
				return error('dwarf: truncated 2-byte form')
			}
			return AttrValue(u64(binary.little_endian_u16(tail[..2]))), pos + 2
		}
		form_data4, form_ref4, form_strp, form_sec_offset {
			if tail.len < 4 {
				return error('dwarf: truncated 4-byte form')
			}
			return AttrValue(u64(binary.little_endian_u32(tail[..4]))), pos + 4
		}
		form_data8, form_ref8, form_ref_sig8 {
			if tail.len < 8 {
				return error('dwarf: truncated 8-byte form')
			}
			return AttrValue(binary.little_endian_u64(tail[..8])), pos + 8
		}
		form_string {
			end := tail.index(u8(0))
			if end < 0 {
				return error('dwarf: unterminated string form')
			}
			return AttrValue(tail[..end].bytestr()), pos + end + 1
		}
		form_udata, form_ref_udata {
			v, nn := decode_u64_checked(tail)!
			return AttrValue(v), pos + nn
		}
		form_sdata {
			v, nn := decode_i64_checked(tail)!
			return AttrValue(i64(v)), pos + nn
		}
		form_addr {
			if tail.len < int(addr_size) {
				return error('dwarf: truncated address form')
			}
			if addr_size == 8 {
				return AttrValue(binary.little_endian_u64(tail[..8])), pos + 8
			}
			return AttrValue(u64(binary.little_endian_u32(tail[..4]))), pos + 4
		}
		form_block, form_exprloc {
			v, nn := decode_u64_checked(tail)!
			if nn > tail.len {
				return error('dwarf: truncated block form')
			}
			if v > u64(tail.len - nn) {
				return error('dwarf: truncated block form')
			}
			end := nn + int(v)
			return AttrValue(tail[nn..end].clone()), pos + end
		}
		form_block1 {
			if tail.len < 1 {
				return error('dwarf: truncated block1 form')
			}
			blen := u64(tail[0])
			if blen + 1 > u64(tail.len) {
				return error('dwarf: truncated block1 form')
			}
			end := 1 + int(blen)
			return AttrValue(tail[1..end].clone()), pos + end
		}
		form_block2 {
			if tail.len < 2 {
				return error('dwarf: truncated block2 form')
			}
			blen := u64(binary.little_endian_u16(tail[..2]))
			if blen + 2 > u64(tail.len) {
				return error('dwarf: truncated block2 form')
			}
			end := 2 + int(blen)
			return AttrValue(tail[2..end].clone()), pos + end
		}
		form_block4 {
			if tail.len < 4 {
				return error('dwarf: truncated block4 form')
			}
			blen := u64(binary.little_endian_u32(tail[..4]))
			if blen + 4 > u64(tail.len) {
				return error('dwarf: truncated block4 form')
			}
			end := 4 + int(blen)
			return AttrValue(tail[4..end].clone()), pos + end
		}
		form_ref_addr {
			// DWARF32: 8 bytes in v2 (address-sized), 4 bytes from v3 onward.
			// 64-bit DWARF is rejected elsewhere.
			ref_size := if version == 2 { int(addr_size) } else { 4 }
			if tail.len < ref_size {
				return error('dwarf: truncated ref_addr form')
			}
			if ref_size == 8 {
				return AttrValue(binary.little_endian_u64(tail[..8])), pos + 8
			}
			return AttrValue(u64(binary.little_endian_u32(tail[..4]))), pos + 4
		}
		form_indirect {
			// The real form follows as a ULEB128.
			v, nn := decode_u64_checked(tail)!
			if v == form_indirect {
				return error('dwarf: nested indirect form')
			}
			return parse_attr_value(data, pos + nn, v, addr_size, version)
		}
		else {
			return error('dwarf: unsupported form ${form}')
		}
	}
}
