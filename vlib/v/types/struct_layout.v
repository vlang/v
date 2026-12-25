module types

import v.flat

// StructLayout holds byte positions for a struct with explicit size or offsets.
pub struct StructLayout {
pub:
	size      int
	alignment int
	offsets   []int
	padding   []int // bytes before each field, followed by trailing padding
}

fn layout_number(attrs []string, kinds_id u32, name string) !int {
	for i, raw in attrs {
		if !attribute_name_is(raw, name) {
			continue
		}
		kinds := flat.source_type_name(kinds_id).split(',')
		value := raw.all_after(':').trim_space()
		if i >= kinds.len || kinds[i] != '2' || value.len == 0 || value.len > 10
			|| !value.bytes().all(it.is_digit()) || value.i64() > max_i32 {
			return error('`@[${name}]` requires a non-negative decimal integer up to `${max_i32}`')
		}
		return value.int()
	}
	return -1
}

fn (mut tc TypeChecker) collect_struct_layout(id flat.NodeId, name_id u32, node &flat.Node) {
	attrs := tc.declaration_attributes[int(id)]
	mut explicit := attrs.any(attribute_name_is(it, 'size'))
	for i in 0 .. node.children_count {
		if explicit {
			break
		}
		meta := tc.a.child_node(node, i).generic_params()
		explicit = meta.len > 1 && meta[1..].any(attribute_name_is(it, 'offset'))
	}
	if !explicit {
		return
	}
	flags := node.typ_text().split(',')
	if node.value.starts_with('C.') || node.value.starts_with('JS.') || node.children_count == 0
		|| 'union' in flags || 'generic' in flags || 'soa' in flags {
		tc.record_error(.assignment_mismatch, 'explicit layout requires a non-empty, non-generic V struct with primitive fields', id)
		return
	}
	if 'minify' in attrs || attrs.any(attribute_name_is(it, '_pack')) {
		tc.record_error(.assignment_mismatch, 'explicit layout cannot be combined with `@[minify]` or `@[_pack]`', id)
		return
	}
	kinds := tc.declaration_attribute_kinds[int(id)]
	size := layout_number(attrs, kinds, 'size') or {
		tc.record_error(.assignment_mismatch, err.msg(), id)
		return
	}
	packed := 'packed' in attrs || '_packed' in attrs
	mut alignment := if 'aligned' in attrs { 16 } else { 1 }
	if 'aligned' !in attrs {
		requested := layout_number(attrs, kinds, 'aligned') or {
			tc.record_error(.assignment_mismatch, err.msg(), id)
			return
		}
		if requested != -1 {
			if requested == 0 || (requested & (requested - 1)) != 0 {
				tc.record_error(.assignment_mismatch, 'struct alignment must be a positive power of two', id)
				return
			}
			alignment = requested
		}
	}
	mut offsets := []int{cap: node.children_count}
	mut padding := []int{cap: node.children_count + 1}
	mut end := i64(0)
	for i in 0 .. node.children_count {
		field_id := tc.a.child(node, i)
		field := tc.a.node(field_id)
		if field.bit_width() > 0 {
			tc.record_error(.assignment_mismatch, 'explicit layout cannot be combined with bitfields', field_id)
			return
		}
		width := match field.typ_text() {
			'u8', 'i8', 'bool', 'char' { 1 }
			'u16', 'i16' { 2 }
			'u32', 'i32', 'rune', 'f32' { 4 }
			'u64', 'i64', 'f64' { 8 }
			'u128', 'i128' { 16 }
			'int', 'uint', 'usize', 'isize' { platform_int_bits() / 8 }
			else {
				tc.record_error(.assignment_mismatch, 'explicit layout requires primitive fields, found `${field.typ_text()}`', field_id)
				return
			}
		}
		field_align := if packed { 1 } else { width }
		if field_align > alignment {
			alignment = field_align
		}
		meta := field.generic_params()
		mut offset := (end + field_align - 1) / field_align * field_align
		if meta.len > 1 {
			requested := layout_number(meta[1..], field.attribute_kinds_id(), 'offset') or {
				tc.record_error(.assignment_mismatch, err.msg(), field_id)
				return
			}
			if requested >= 0 {
				offset = requested
			}
		}
		if offset < end {
			tc.record_error(.assignment_mismatch, 'field offset `${offset}` overlaps a previous field ending at byte `${end}` (exclusive)', field_id)
			return
		}
		if offset % field_align != 0 {
			tc.record_error(.assignment_mismatch, 'field offset `${offset}` must be a multiple of `${field_align}` or use `@[packed]`', field_id)
			return
		}
		offsets << int(offset)
		padding << int(offset - end)
		end = offset + width
	}
	minimum := (end + alignment - 1) / alignment * alignment
	if minimum > max_i32 {
		tc.record_error(.assignment_mismatch, 'struct size exceeds the explicit layout limit of `${max_i32}` bytes', id)
		return
	}
	if size >= 0 && (size < minimum || size % alignment != 0) {
		tc.record_error(.assignment_mismatch, 'struct size must be at least `${minimum}` and a multiple of `${alignment}`', id)
		return
	}
	total := if size >= 0 { size } else { int(minimum) }
	padding << total - int(end)
	tc.struct_layouts[name_id] = StructLayout{
		size:      total
		alignment: alignment
		offsets:   offsets
		padding:   padding
	}
}
