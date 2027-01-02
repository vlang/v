module transform

// StructFieldNameFilter records, as bits, the name of every field of every struct
// in `structs` when it was built. A name without its bit is the field of none of
// them, so looking it up in any struct finds nothing: most method names are the
// field of no struct. The filter describes `count` structs; a transformer that
// has registered another one since (a closure capture context, an appended
// declaration) does not consult it.
struct StructFieldNameFilter {
mut:
	count int
	bits  [1024]u64
}

@[direct_array_access; inline]
fn struct_field_name_bit(name string) u32 {
	mut h := u32(2166136261)
	for ch in name {
		h = (h ^ u32(ch)) * 16777619
	}
	return (h ^ (h >> 16)) & 0xffff
}

// prepare_struct_field_name_filter lists the field names of the collected structs.
@[direct_array_access]
fn (mut t Transformer) prepare_struct_field_name_filter() {
	mut filter := &StructFieldNameFilter{
		count: t.structs.len
	}
	for _, info in t.structs {
		for field in info.fields {
			bit := struct_field_name_bit(field.name)
			filter.bits[bit >> 6] |= u64(1) << (bit & 63)
		}
	}
	t.struct_field_name_filter = filter
}

// struct_field_name_may_exist reports whether some struct may have a field called
// `name`. It answers false only while the filter still describes every struct.
@[direct_array_access; inline]
fn (t &Transformer) struct_field_name_may_exist(name string) bool {
	filter := t.struct_field_name_filter
	if isnil(filter) || filter.count != t.structs.len { return true }
	bit := struct_field_name_bit(name)
	return filter.bits[bit >> 6] & (u64(1) << (bit & 63)) != 0
}
