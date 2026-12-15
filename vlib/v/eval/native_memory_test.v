module eval

import v.flat

fn test_eval_string_buffer_offsets_and_lengths() {
	mut e := create()
	e.run_text('
fn main() {
	text := "abcde"
	pointer := text.str
	assert unsafe { pointer[0] } == `a`
	assert unsafe { pointer[5] } == 0
	assert unsafe { (pointer + 2).vstring_with_len(2) } == "cd"
	assert unsafe { pointer.vstring() } == text
	assert pointer == text.str
}
') or { panic(err) }
}

fn test_eval_allocated_memory_integer_views_and_copy() {
	mut e := create()
	e.run_text('
fn main() {
	unsafe {
		buffer := malloc(16)
		mut words := &u32(buffer)
		words[0] = u32(0x12345678)
		words[1] = u32(0xabcdef01)
		assert words[0] == u32(0x12345678)
		assert words[1] == u32(0xabcdef01)
		bytes := &u8(buffer)
		assert bytes[0] == u8(0x78)
		assert bytes[3] == u8(0x12)
		copy := malloc(16)
		vmemcpy(copy, buffer, 8)
		assert (&u32(copy))[1] == u32(0xabcdef01)
		vmemmove(bytes + 1, bytes, 4)
		assert bytes[1] == u8(0x78)
		assert bytes[4] == u8(0x12)
		vmemset(copy, 0, 16)
		assert (&u64(copy))[0] == 0
		free(buffer)
		free(copy)
	}
}
') or { panic(err) }
}

fn test_eval_memory_struct_fields_and_pointer_integer_roundtrip() {
	mut e := create()
	e.run_text('
struct Record {
mut:
	count u32
	name string
	next &Record = unsafe { nil }
}
fn main() {
	unsafe {
		mut records := &Record(vcalloc(int(sizeof(Record)) * 2))
		assert records.count == 0
		assert isnil(records.next)
		records[0] = Record{count: 4, name: "first"}
		records[1] = Record{count: 9, name: "second", next: records}
		assert records[1].next.name == "first"
		field := &records[1].count
		*field += 3
		assert records[1].count == 12
		address := u64(voidptr(records + 1))
		alias := &Record(voidptr(address))
		assert alias == records + 1
		assert alias.name == "second"
		free(records)
	}
}
') or { panic(err) }
}

fn test_eval_reallocation_preserves_contents_and_invalidates_old_storage() {
	mut e := create()
	e.run_text('
fn main() {
	unsafe {
		mut data := &u8(malloc(2))
		data[0] = `o`
		data[1] = `k`
		grown := &u8(realloc(data, 4))
		assert grown.vstring_with_len(2) == "ok"
		grown[2] = `!`
		assert grown.vstring_with_len(3) == "ok!"
		free(grown)
	}
}
') or { panic(err) }
}

fn test_eval_memory_rejects_invalid_access_without_reading_host_memory() {
	for source in [
		'fn main() { unsafe { data := &u8(malloc(2)); println(data[2]) } }',
		'fn main() { unsafe { data := &u8(malloc(2)); free(data); println(data[0]) } }',
		'fn main() { unsafe { data := &u8(malloc(2)); free(data); free(data) } }',
		'fn main() { unsafe { data := "abc".str; data[0] = `x` } }',
		'fn main() { unsafe { data := &u8(1234); println(data[0]) } }',
	] {
		mut e := create()
		e.run_text(source) or {
			assert err.msg().starts_with('v.eval:'), err.msg()
			continue
		}
		assert false, source
	}
}

fn test_eval_memory_copy_preserves_managed_aggregate_contents() {
	mut e := create()
	e.run_text('
struct Item {
mut:
	value u32
	text string
	items []int
}
fn main() {
	mut source := [Item{value: 7, text: "alpha", items: [4, 5]}, Item{value: 11, text: "beta"}]
	mut result := []Item{len: 2}
	unsafe {
		buffer := &Item(malloc(int(sizeof(Item)) * 2))
		vmemcpy(buffer, source.data, int(sizeof(Item)) * 2)
		assert buffer[0].items[1] == 5
		assert buffer[1].text == "beta"
		buffer[1].value = 13
		vmemcpy(result.data, buffer, int(sizeof(Item)) * 2)
		assert result[0].value == 7
		assert result[1].value == 13
		assert result[0].text == "alpha"
		vmemset(result.data, 0, int(sizeof(Item)) * 2)
		assert result[0].value == 0
		assert result[1].text == ""
		assert result[0].items.len == 0
		free(buffer)
	}
}
') or { panic(err) }
}

fn test_eval_borrowed_strings_keep_allocation_identity_and_clone_is_independent() {
	mut e := create()
	e.run_text('
fn main() {
	unsafe {
		data := &u8(malloc(4))
		vmemcpy(data, "abc".str, 3)
		data[3] = 0
		borrowed := tos(data, 3)
		copied := tos_clone(data)
		assert borrowed.str == data
		data[0] = `z`
		assert borrowed == "zbc"
		assert copied == "abc"
		view := string{str: data + 1, len: 2}
		assert view == "bc"
		data[1] = `x`
		assert view == "xc"
		assert (data + 3) - data == 3
		assert data < data + 1
		assert data + 1 <= data + 1
		free(borrowed.str)
	}
}
') or { panic(err) }
}

fn test_eval_native_byte_search_and_copy_return_managed_addresses() {
	mut e := create()
	e.run_text('
fn main() {
	text := "alpha beta"
	unsafe {
		found := &u8(C.memchr(text.str, `b`, uint(text.len)))
		assert found - text.str == 6
		assert found.vstring_with_len(4) == "beta"
		assert isnil(C.memchr(text.str, `z`, uint(text.len)))
		duplicate := &u8(C.strdup(text.str))
		assert duplicate.vstring() == text
		assert duplicate != text.str
		free(duplicate)
	}
}
') or { panic(err) }
}

fn test_eval_string_headers_preserve_literal_and_owned_flags() {
	mut e := create()
	e.run_text('
struct StringHeader {
mut:
	data &u8
	length int
	literal int
}
fn main() {
	literal := "abc"
	owned := literal.clone()
	assert literal.is_lit == 1
	assert owned.is_lit == 0
	unsafe {
		data := &u8(malloc(4))
		vmemcpy(data, literal.str, 4)
		borrowed := tos(data, 3)
		marked := data.vstring_literal_with_len(3)
		assert borrowed.is_lit == 0
		assert marked.is_lit == 1
		assert borrowed.str == marked.str
		assert string{str: data, len: 3, is_lit: 1}.is_lit == 1
		storage := malloc(int(sizeof(string)) * 2)
		strings := &string(storage)
		strings[0] = borrowed
		strings[1] = marked
		headers := &StringHeader(storage)
		assert headers[0].literal == 0
		assert headers[1].literal == 1
		headers[0].literal = 1
		restored := *strings
		assert restored.is_lit == 1
		assert restored == literal
		free(owned.str)
		free(data)
		free(storage)
	}
}
') or { panic(err) }
}

fn test_eval_string_serialization_uses_32_bit_pointer_and_integer_layouts() {
	mut e := create()
	e.sizeof_type_bindings[flat.source_type_voidptr] = TypeLayout{ size: 4, align: 4 }
	e.sizeof_type_bindings[flat.source_type_int] = TypeLayout{ size: 4, align: 4 }
	e.sizeof_type_bindings[flat.source_type_string] = TypeLayout{ size: 12, align: 4 }
	header := e.memory_allocate(12) or { panic(err) }
	text := e.runtime_string_literal('abc')
	e.memory_write_value(header.allocation, 0, flat.source_type_string, Value(text)) or { panic(err) }
	length := e.memory_read_value(header.allocation, 4, flat.source_type_int) or { panic(err) }
	literal := e.memory_read_value(header.allocation, 8, flat.source_type_int) or { panic(err) }
	assert length == Value(i64(3))
	assert literal == Value(i64(1))
	// Reconstruct from the bytes after changing a header field through its integer view.
	e.memory_write_value(header.allocation, 8, flat.source_type_int, Value(i64(0))) or { panic(err) }
	read := e.memory_read_value(header.allocation, 0, flat.source_type_string) or { panic(err) }
	assert read == Value('abc')
	assert e.string_literal_flag(read as string) == 0
}
