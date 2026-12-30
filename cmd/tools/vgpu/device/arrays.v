module device

// The first 32 units hold ordinary arrays. In the next unit the low
// 20 bits encode two dimensions and the remaining four bits the row tag.
const array_unit = u32(1 << 24)
const fixed_base = array_unit + (10 << 16)
const fixed_unit = u32(1 << 15)
// Longer single rows have their own range outside the 32 dynamic ranks.
// Preserve the compact encoding of short rows inside nested arrays.
const long_row_base = 35 * array_unit
const max_row_length = 4 * fixed_unit
const matrix_base = 33 * array_unit
const matrix_dim = u32(1 << 10)

// A sum row uses 16 bits for the declaration and 12 for length minus one.
const sum_array_base = 36 * array_unit
const sum_row_limit = u32(4096)
const sum_array_limit = sum_array_base + 65536 * sum_row_limit

fn sum_array(t u32) bool {
	return t >= sum_array_base && t < sum_array_limit
}

fn array_of_sums(count u32, decl u32) u32 {
	if count == 0 || count > sum_row_limit || decl > 65535 { return 0 }
	return sum_array_base + decl * sum_row_limit + count - 1
}

fn array_sum_id(t u32) u32 {
	return (t - sum_array_base) / sum_row_limit
}

// Fixed arrays of integer aliases keep the scalar kind and the 16-bit
// declaration id together. The low byte stores the length minus one.
// Scalar kinds start at one. Place the first kind immediately after sums.
const alias_array_base = sum_array_limit - array_unit
const alias_i32 = u32(9)
const alias_last = u32(12)

fn alias_array(t u32) bool {
	return t >= sum_array_limit && t < alias_array_base + (alias_last + 1) * array_unit
}

fn array_of_alias(count u32, alias_id u32) u32 {
	if count == 0 || count > 256 || alias_id < 65536 || (alias_id >> 16) > alias_last { return 0 }
	return alias_array_base + (alias_id << 8) + count - 1
}

fn array_alias_id(t u32) u32 {
	return (t - alias_array_base) >> 8
}

fn matrix_type(t u32) bool {
	return t >= matrix_base && t < matrix_base + array_unit
}

fn dimension_value(src []u8, n Token) u32 {
	if n.kind != u32(Kind.number) { return 0 }
	mut count := u32(0)
	mut p := n.start
	for p < n.end {
		if !digit(src[p]) { return 0 }
		count = count * 10 + u32(src[p]) - `0`
		if count > max_row_length { return 0 }
		p++
	}
	return count
}

// Each fixed record array encodes a 16-bit declaration index and an
// eight-bit length minus one. Keep it outside the ordinary rank range.
const record_array_base = 34 * array_unit

fn record_array(t u32) bool {
	return t >= record_array_base && t < record_array_base + array_unit
}

fn array_of_records(count u32, decl u32) u32 {
	if count == 0 || count > 256 || decl > 65535 { return 0 }
	return record_array_base + (decl << 8) + count - 1
}

fn array_record_id(t u32) u32 {
	return (t - record_array_base) >> 8
}

// Structs have no tuple result. Use that byte for layout and ownership.
const owns_fixed_arrays = u32(128)

fn record_alignment(src []u8, n Token) u32 {
	size := dimension_value(src, n)
	if size == 0 || size > 64 || (size & (size - 1)) != 0 { return 0 }
	return size
}

fn record_stride(fields u32, layout u32) u32 {
	mut alignment := layout & (owns_fixed_arrays - 1)
	if alignment < 8 { alignment = 8 }
	mut bytes := fields * 8
	if bytes == 0 { bytes = 8 }
	return (bytes + alignment - 1) & ~(alignment - 1)
}

fn shift_count(src []u8, bits Token) u32 {
	shift := dimension_value(src, bits)
	if shift == 0 && !spelling(src, bits, '0') { return 64 }
	return shift
}

fn shifted_dimension(src []u8, base Token, bits Token) u32 {
	n := dimension_value(src, base)
	shift := shift_count(src, bits)
	if shift > 17 || n > (max_row_length >> shift) { return 0 }
	return n << shift
}

fn long_row(t u32) bool {
	return t >= long_row_base && t < long_row_base + 11 * max_row_length
}

fn fixed_row(count u32, tag u32, rank u32) u32 {
	if count == 0 || count > max_row_length { return 0 }
	if count > fixed_unit {
		if rank != 0 { return 0 }
		return long_row_base + tag * (max_row_length / fixed_unit) + count - 1
	}
	return rank * array_unit + fixed_base + tag + count - 1
}

fn row_tag(t u32) u32 {
	if long_row(t) { return (t - long_row_base) / max_row_length }
	return (t - fixed_base) / fixed_unit
}

fn fixed_length(t u32) u32 {
	if sum_array(t) { return (t & (sum_row_limit - 1)) + 1 }
	if long_row(t) { return (t & (max_row_length - 1)) + 1 }
	if alias_array(t) || record_array(t) { return (t & 255) + 1 }
	if matrix_type(t) {
		return (t & (matrix_dim - 1)) + 1
	}
	if t >= fixed_base && t < fixed_base + 11 * fixed_unit {
		return (t & (fixed_unit - 1)) + 1
	}
	return 0
}

fn matrix_of(rows u32, row u32) u32 {
	cols := fixed_length(row)
	if rows == 0 || rows > matrix_dim || cols == 0 || cols > matrix_dim || matrix_type(row) || sum_array(row) || alias_array(row) || record_array(row) {
		return 0
	}
	tag := (row - fixed_base) / fixed_unit
	return matrix_base + (tag << 20) + (cols - 1) * matrix_dim + rows - 1
}

fn matrix_row(t u32) u32 {
	tag := (t - matrix_base) >> 20
	return fixed_base + tag * fixed_unit + ((t / matrix_dim) & (matrix_dim - 1))
}

fn fixed_i32(t u32) bool {
	if alias_array(t) { return (array_alias_id(t) >> 16) == alias_i32 }
	return fixed_length(t) != 0 && row_tag(t) == 3
}

// The low byte of an unflagged map value is its scalar type. Reserve
// the next block for channels carrying those same scalar types.
const channel_slot_base = u32(256)

fn channel_slot(value u32) bool {
	return value >= channel_slot_base && value < channel_slot_base * 2
}

fn map_key_index(src []u8, key Token) u32 {
	if spelling(src, key, 'string') { return 0 }
	if spelling(src, key, 'int') { return 1 }
	if spelling(src, key, 'u32') { return 2 }
	if spelling(src, key, 'u64') { return 3 }
	return 4
}

fn map_prefix_key(src []u8, tokens []Token, i u32) u32 {
	if !spelling(src, tokens[i], 'map') || tokens[i + 1].kind != `[`
		|| tokens[i + 2].kind != u32(Kind.name) || tokens[i + 3].kind != `]` {
		return 4
	}
	return map_key_index(src, tokens[i + 2])
}

// A nested scalar map has a spare byte above its element type. Store the
// inner key there until lookup, when it moves to the ordinary key bits.
// Named values use the whole declaration id and retain string keys.
const inner_key_shift = u32(8)
const map_key_unit = u32(1 << 20)
const map_record_flag = u32(1 << 18)
const map_enum_flag = u32(1 << 19)

fn inner_map_offset(value u32) u32 {
	if (value & (map_record_flag | map_enum_flag)) != 0 { return value }
	key := (value >> inner_key_shift) & 3
	return (value & ~(u32(3) << inner_key_shift)) | (key * map_key_unit)
}

// Integer aliases keep their width and declaration id in the low bits.
// Reserve a separate pointer range between record links and named C pointers.
const alias_pointer_base = record_link_limit
const alias_pointer_limit = alias_pointer_base + ((alias_last + 1) << 16)

fn alias_pointer(t u32) bool {
	return t >= alias_pointer_base && t < alias_pointer_limit
}

// Keep a complete map type in a separate pointer range. References share
// the heap header, so dereferencing changes only the static type.
const map_ref_base = alias_pointer_limit
const map_ref_limit = map_ref_base + record_ref_base

fn map_reference(t u32) bool {
	return t >= map_ref_base && t < map_ref_limit
}

fn map_read_type(t u32) u32 {
	if map_reference(t) { return t - map_ref_base }
	return t
}

// An integer alias key needs its declaration id during iteration. Use the
// high bits for the scalar value type and one more bit for a dynamic array.
const alias_key_slots = u32(1 << 21)
const alias_key_array = u32(1 << 20)

fn alias_key_offset(id u32, value u32, list bool) u32 {
	mut offset := (value << 16) | id
	if list { offset |= alias_key_array }
	return offset
}

fn alias_key_value(offset u32) u32 {
	value := (offset >> 16) & 15
	if (offset & alias_key_array) != 0 { return array_unit + value }
	return value
}

// Only a single local or qualified declaration can supply a named map key.
fn alias_key_end(src []u8, tokens []Token, i u32) u32 {
	if !spelling(src, tokens[i], 'map') || tokens[i + 1].kind != `[` { return 0 }
	after := name_end(tokens, i + 2)
	if after == 0 || tokens[after].kind != `]` { return 0 }
	return after
}

// Match both local.delete(key) and owner.field.delete(key).
fn map_delete_start(src []u8, tokens []Token, i u32) u32 {
	if tokens[i].kind != u32(Kind.name) || tokens[i + 1].kind != `.` { return 0 }
	mut method := i + 2
	if tokens[method].kind == u32(Kind.name) && tokens[method + 1].kind == `.` { method += 2 }
	if !spelling(src, tokens[method], 'delete') || tokens[method + 1].kind != `(` { return 0 }
	return method + 2
}
