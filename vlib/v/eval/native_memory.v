module eval

import math
import v.flat

const memory_page_size = 4096

struct MemoryState {
mut:
	next_address    i64 = 65536
	allocations     []&MemoryAllocation
	addresses       map[i64]ReferenceValue
	identities      map[string]i64
	strings         map[string]MemoryStringReference
	managed_strings []ManagedMemoryString
}

struct MemoryStringReference {
	// Retain the host buffer while its address identifies simulated storage.
	// Otherwise GC can reuse that address for a different string of equal length.
	source    string
	reference ReferenceValue
}

@[heap]
struct MemoryAllocation {
	address i64
	size    i64
mut:
	pages          map[i64][]u8
	objects        map[i64]MemoryObject
	freed          bool
	readonly       bool
	string_literal bool
	string_views   []MemoryStringView
	object_pages   map[i64][]i64
}

struct MemoryStringView {
	offset i64
	bytes  []u8
}

struct ManagedMemoryString {
	reference ReferenceValue
	bytes     []u8
}

struct MemoryObject {
	typ   u32
	size  i64
	value Value
}

struct MemoryObjectEntry {
	offset i64
	object MemoryObject
}

struct RuntimeStringMemoryMethod {
	found  bool
	result MethodCallResult
}

fn is_nil_reference(reference ReferenceValue) bool {
	return isnil(reference.cell) && isnil(reference.allocation)
}

fn (e &Eval) memory_allocate(size i64) !ReferenceValue {
	if size < 0 || size > i64(1) << 40 {
		return reference_error('v.eval: invalid allocation size ${size}')
	}
	mut state := e.memory
	address := state.next_address
	state.next_address += sizeof_aligned_size(size + 1, memory_page_size)
	allocation := &MemoryAllocation{ address: address, size: size }
	state.allocations << allocation
	return ReferenceValue{ type_name: flat.source_type_voidptr, allocation: allocation }
}

fn (e &Eval) string_reference(value string) ReferenceValue {
	if isnil(value.str) && value.len == 0 {
		return ReferenceValue{ type_name: flat.source_type_composition_one(.pointer, flat.source_type_u8) }
	}
	// The host address is used only as an internal identity key, never as interpreted memory.
	key := '${uint(value.str)}:${value.len}'
	if cached := e.memory.strings[key] { return cached.reference }
	mut reference := e.memory_allocate(value.len + 1) or { return ReferenceValue{} }
	reference = ReferenceValue{ ...reference, type_name: flat.source_type_composition_one(.pointer, flat.source_type_u8) }
	mut allocation := reference.allocation
	for i, byte in value { memory_put_byte(mut allocation, i, byte) }
	// Ordinary host strings are copied into protected storage. Only existing
	// evaluator-owned borrowed views can propagate pointer writes to a string.
	allocation.readonly = true
	allocation.string_literal = value.is_lit == 1
	mut state := e.memory
	state.strings[key] = MemoryStringReference{ source: value, reference: reference }
	return reference
}

fn (e &Eval) runtime_string_literal(value string) string {
	return string{ str: value.str, len: value.len, is_lit: 1 }
}

fn (e &Eval) string_literal_flag(value string) i64 {
	return i64(value.is_lit)
}

fn (mut e Eval) maybe_call_string_memory_method(receiver string, method_name string, args []Value) !RuntimeStringMemoryMethod {
	if method_name != 'free' { return RuntimeStringMemoryMethod{} }
	if e.comptime_mode {
		return error('vmeta: pointer operations are not available at compile time')
	}
	if args.len != 0 { return error('v.eval: string.free expects no arguments') }
	unchanged := RuntimeStringMemoryMethod{
		found:  true
		result: MethodCallResult{ value: void_value(), receiver: receiver }
	}
	if e.prefs.user_defines.any(it.all_before('=').trim_space() == 'prealloc') { return unchanged }
	if receiver.is_lit == -98761234 {
		e.write_stdout('double string.free() detected\n')
		return unchanged
	}
	if receiver.is_lit == 1 || isnil(receiver.str) { return unchanged }
	key := '${uint(receiver.str)}:${receiver.len}'
	if cached := e.memory.strings[key] {
		pointer := cached.reference
		if is_nil_reference(pointer) { return unchanged }
		e.maybe_call_memory_builtin('builtin', 'free', [Value(pointer)])!
	}
	// A host string whose buffer has never escaped has no simulated allocation.
	// Freeing only its evaluated header avoids copying that buffer just to discard it.
	// The nil host pointer is confined to this empty freed header.
	freed := string{ str: unsafe { nil }, len: 0, is_lit: -98761234 }
	return RuntimeStringMemoryMethod{
		found:  true
		result: MethodCallResult{ value: void_value(), receiver_changed: true, receiver: Value(freed) }
	}
}

fn (e &Eval) memory_string_offsets() (i64, i64) {
	pointer := e.sizeof_type_layout(flat.source_type_voidptr, 'builtin', [])
	integer := e.sizeof_type_layout(flat.source_type_int, 'builtin', [])
	length := sizeof_aligned_size(pointer.size, integer.align)
	return length, length + integer.size
}

fn memory_check(allocation &MemoryAllocation, offset i64, size i64) ! {
	if allocation.freed { return reference_error('v.eval: access to freed memory') }
	if offset < 0 || size < 0 || offset > allocation.size || size > allocation.size - offset {
		return reference_error('v.eval: pointer access out of bounds')
	}
}

fn memory_byte(allocation &MemoryAllocation, offset i64) u8 {
	if page := allocation.pages[offset / memory_page_size] {
		return page[int(offset % memory_page_size)]
	}
	return 0
}

fn memory_put_byte(mut allocation MemoryAllocation, offset i64, value u8) {
	page_index := offset / memory_page_size
	if page_index !in allocation.pages {
		if value == 0 { return }
		allocation.pages[page_index] = []u8{len: memory_page_size}
	}
	mut page := allocation.pages[page_index] or { return }
	page[int(offset % memory_page_size)] = value
	for view in allocation.string_views {
		if offset >= view.offset && offset - view.offset < view.bytes.len - 1 {
			// The view retains this evaluator-owned byte array; aliases share its contents.
			mut bytes := unsafe { view.bytes }
			bytes[int(offset - view.offset)] = value
		}
	}
}

fn (e &Eval) reference_pointee_type(reference ReferenceValue) u32 {
	typ := if reference.type_name == flat.source_type_voidptr && reference.storage_type != 0 {
		reference.storage_type
	} else {
		reference.type_name
	}
	if typ in [flat.source_type_voidptr, flat.source_type_byteptr, flat.source_type_charptr] {
		return flat.source_type_u8
	}
	return e.dereferenced_type_name(typ)
}

fn (e &Eval) managed_storage_type(reference ReferenceValue) u32 {
	return e.reference_pointee_type(ReferenceValue{
		type_name: if reference.storage_type != 0 {
			reference.storage_type
		} else {
			reference.type_name
		}
	})
}

fn (e &Eval) is_managed_memory_view(reference ReferenceValue) bool {
	return !isnil(reference.cell) && (reference.offset != 0
		|| (e.reference_pointee_type(reference) == flat.source_type_u8
			&& e.memory_type(e.managed_storage_type(reference)) != flat.source_type_u8))
}

// managed_memory_location keeps byte views anchored to their typed storage. Array
// data references expose initialized capacity, while scalar/field views stay bounded.
fn (e &Eval) managed_memory_location(reference ReferenceValue, length i64) !(ReferenceValue, i64) {
	if isnil(reference.cell) { return reference_error('v.eval: cannot dereference a nil pointer') }
	storage_type := e.managed_storage_type(reference)
	size := e.sizeof_type_name(storage_type)
	if size <= 0 || length < 0 {
		return reference_error('v.eval: memory operation requires a sized type')
	}
	mut base := ReferenceValue{
		...reference
		type_name:    flat.source_type_composition_one(.pointer, storage_type)
		storage_type: 0
		offset:       0
	}
	mut lower := i64(0)
	mut upper := size
	mut index := i64(0)
	mut indexed := false
	if base.steps.len > 0 && base.steps.last().kind == .index {
		prefix := ReferenceValue{ ...base, steps: base.steps[..base.steps.len - 1].clone() }
		container := e.reference_read(prefix)!
		if container is ArrayValue {
			index = e.value_as_int(base.steps.last().index)!
			count := i64(if container.is_fixed {
				container.array_len()
			} else {
				container.array_storage_capacity()
			})
			if index < 0 || index > count || count > i64(0x7fffffffffffffff) / size {
				return reference_error('v.eval: pointer access out of bounds')
			}
			lower = -index * size
			upper = (count - index) * size
			indexed = true
		}
	}
	if reference.offset < lower || reference.offset > upper || length > upper - reference.offset {
		return reference_error('v.eval: pointer access out of bounds')
	}
	if !indexed { return base, reference.offset }
	mut delta := reference.offset / size
	mut remainder := reference.offset % size
	if remainder < 0 {
		delta--
		remainder += size
	}
	mut steps := base.steps.clone()
	steps[steps.len - 1] = LvalueStep{ ...steps.last(), index: Value(index + delta) }
	base = ReferenceValue{ ...base, steps: steps }
	return base, remainder
}

fn (e &Eval) reference_address(reference ReferenceValue) !i64 {
	if is_nil_reference(reference) { return 0 }
	if !isnil(reference.allocation) {
		flat_reference := e.memory_flat_reference(reference)!
		return flat_reference.allocation.address + flat_reference.offset
	}
	mut key := '${uint(reference.cell)}'
	for step in reference.steps {
		key += ':${step.kind}:${step.field_name}'
		if step.kind == .index { key += ':${e.value_string(step.index)}' }
	}
	if reference.offset != 0 { key += ':byte:${reference.offset}' }
	if address := e.memory.identities[key] { return address }
	mut state := e.memory
	address := state.next_address
	state.next_address += sizeof_aligned_size(e.sizeof_type_name(e.reference_pointee_type(reference)) + 1, 16)
	state.identities[key] = address
	state.addresses[address] = reference
	return address
}

fn (e &Eval) reference_from_address(address i64, typ u32) !ReferenceValue {
	if address == 0 { return ReferenceValue{ type_name: typ } }
	if reference := e.memory.addresses[address] {
		cast := e.cast_reference(reference, typ)!
		return cast as ReferenceValue
	}

	// Allocation addresses increase monotonically, including gaps used for managed cells.
	mut low := 0
	mut high := e.memory.allocations.len
	for low < high {
		middle := low + (high - low) / 2
		if e.memory.allocations[middle].address <= address {
			low = middle + 1
		} else {
			high = middle
		}
	}
	if low > 0 {
		allocation := e.memory.allocations[low - 1]
		if address <= allocation.address + allocation.size {
			return ReferenceValue{ type_name: typ, allocation: allocation, offset: address - allocation.address }
		}
	}

	return reference_error('v.eval: native pointer casts are not supported for unknown addresses')
}

fn (e &Eval) memory_field(type_name u32, field_name string) !(i64, u32) {
	info := e.struct_info(type_name)
	mut offset := i64(0)
	for field in e.struct_fields(type_name) {
		layout := e.sizeof_type_layout(field.typ, field.module_name, [])
		alignment := if info.pack > 0 && info.pack < layout.align {
			info.pack
		} else {
			layout.align
		}
		if !info.is_union { offset = sizeof_aligned_size(offset, alignment) }
		if field.name == field_name {
			return offset, e.qualify_nested_type_name(field.module_name, field.typ)
		}
		if !info.is_union { offset += layout.size }
	}
	return reference_error('v.eval: unknown memory field `${field_name}`')
}

fn (e &Eval) memory_flat_reference(reference ReferenceValue) !ReferenceValue {
	if reference.steps.len == 0 { return reference }
	mut offset := reference.offset
	mut typ := if reference.root_type != 0 {
		reference.root_type
	} else {
		e.reference_pointee_type(reference)
	}
	for step in reference.steps {
		if step.kind == .selector {
			field_offset, field_type := e.memory_field(typ, step.field_name)!
			offset += field_offset
			typ = field_type
		} else if step.kind == .index && is_fixed_array_type_name(typ) {
			typ = fixed_array_elem_type_name(typ)
			offset += e.value_as_int(step.index)! * e.sizeof_type_name(typ)
		} else {
			return reference_error('v.eval: unsupported memory reference path')
		}
	}
	return ReferenceValue{
		...reference
		offset:       offset
		steps:        []
		root_type:    0
		type_name:    flat.source_type_composition_one(.pointer, typ)
		storage_type: 0
	}
}

fn (e &Eval) reference_offset(reference ReferenceValue, delta i64) !ReferenceValue {
	if is_nil_reference(reference) { return reference_error('v.eval: pointer arithmetic on nil') }
	if !isnil(reference.allocation) {
		flat_reference := e.memory_flat_reference(reference)!
		size := e.sizeof_type_name(e.reference_pointee_type(flat_reference))
		if size <= 0 || delta > reference.allocation.size / size || delta < -reference.allocation.size / size {
			return reference_error('v.eval: pointer offset out of bounds')
		}
		offset := flat_reference.offset + delta * size
		memory_check(reference.allocation, offset, 0)!
		return ReferenceValue{ ...flat_reference, offset: offset }
	}
	if delta == 0 { return reference }
	if e.is_managed_memory_view(reference) || reference.storage_type != 0 {
		size := e.sizeof_type_name(e.reference_pointee_type(reference))
		if size <= 0 || delta > i64(0x7fffffffffffffff) / size || delta < -i64(0x7fffffffffffffff) / size {
			return reference_error('v.eval: pointer offset out of bounds')
		}
		shift := delta * size
		if (shift > 0 && reference.offset > i64(0x7fffffffffffffff) - shift)
			|| (shift < 0 && reference.offset < -i64(0x7fffffffffffffff) - shift) {
			return reference_error('v.eval: pointer offset out of bounds')
		}
		base, remainder := e.managed_memory_location(ReferenceValue{ ...reference, offset: reference.offset + shift }, 0)!
		return ReferenceValue{ ...reference, steps: base.steps, offset: remainder }
	}
	if reference.steps.len > 0 && reference.steps.last().kind == .index {
		mut steps := reference.steps.clone()
		last := steps.last()
		steps[steps.len - 1] = LvalueStep{ ...last, index: Value(e.value_as_int(last.index)! + delta) }
		return ReferenceValue{ ...reference, steps: steps }
	}
	return reference_error('v.eval: pointer arithmetic requires allocated or array storage')
}

fn (e &Eval) memory_type(type_name u32) u32 {
	if alias := e.type_alias_info_in_module(type_name, e.current_module_name()) {
		return e.memory_type(e.qualify_declared_type_name(alias.module_name, alias.file_name, alias.target))
	}
	return type_name
}

fn (e &Eval) memory_read(reference ReferenceValue) !Value {
	ref := e.memory_flat_reference(reference)!
	return e.memory_read_value(ref.allocation, ref.offset, e.reference_pointee_type(ref))
}

fn (e &Eval) memory_read_value(allocation &MemoryAllocation, offset i64, type_name u32) !Value {
	typ := e.memory_type(type_name)
	size := e.sizeof_type_name(typ)
	memory_check(allocation, offset, size)!
	if object := allocation.objects[offset] {
		if object.typ == typ { return object.value }
	}
	for at in memory_object_offsets(allocation, offset, size) {
		object := allocation.objects[at] or { continue }
		if at <= offset && offset + size <= at + object.size {
			if value := e.memory_object_value(object.value, object.typ, offset - at, typ) {
				return value
			}
		}
	}
	mut bits := u64(0)
	for i := i64(0); i < size && i < 8; i++ {
		bits |= u64(memory_byte(allocation, offset + i)) << u64(i * 8)
	}
	if is_reference_type(typ) { return e.reference_from_address(i64(bits), typ)! }
	if typ == flat.source_type_bool { return Value(bits != 0) }
	if typ == flat.source_type_f32 { return Value(f64(math.f32_from_bits(u32(bits)))) }
	if typ == flat.source_type_f64 { return Value(math.f64_from_bits(bits)) }
	if comptime_is_integer_type(typ) { return Value(e.comptime_integer_cast(i64(bits), typ)) }
	if typ in e.enum_fields { return EnumValue{ type_name: typ, value: i64(bits) } }
	if typ == flat.source_type_string {
		length_offset, literal_offset := e.memory_string_offsets()
		pointer := e.memory_read_value(allocation, offset, flat.source_type_voidptr)!
		if pointer !is ReferenceValue {
			return reference_error('v.eval: string storage expects a pointer')
		}
		length := e.memory_read_value(allocation, offset + length_offset, flat.source_type_int)!
		literal := e.memory_read_value(allocation, offset + literal_offset, flat.source_type_int)!
		return e.reference_string_with_flag(pointer, e.value_as_int(length)!, e.value_as_int(literal)!)!
	}
	mut value := Value(VoidValue{})
	if is_fixed_array_type_name(typ) {
		elem_type := fixed_array_elem_type_name(typ)
		elem_size := e.sizeof_type_name(elem_type)
		mut values := []Value{cap: int(size / elem_size)}
		for at := i64(0); at < size; at += elem_size {
			values << e.memory_read_value(allocation, offset + at, elem_type)!
		}
		value = ArrayValue{ elem_type_name: elem_type, values: values, is_fixed: true }
	} else if e.struct_info(typ).name != 0 {
		mut values := map[string]Value{}
		for field in e.struct_fields(typ) {
			at, field_type := e.memory_field(typ, field.name)!
			values[field.name] = e.memory_read_value(allocation, offset + at, field_type)!
		}
		value = StructValue{ type_name: typ, fields: values }
	} else {
		mut context := *e
		value = context.zero_value_for_type_name(typ)!
	}
	// Allocations are owned by the evaluator; pointer aliases must update the same storage.
	mut storage := unsafe { allocation }
	memory_store_object(mut storage, offset, MemoryObject{ typ: typ, size: size, value: value })
	return value
}

fn (e &Eval) memory_write(reference ReferenceValue, value Value) ! {
	ref := e.memory_flat_reference(reference)!
	if ref.allocation.readonly {
		return reference_error('v.eval: cannot write immutable string storage')
	}
	e.memory_write_value(ref.allocation, ref.offset, e.reference_pointee_type(ref), value)!
}

fn (e &Eval) memory_write_value(allocation &MemoryAllocation, offset i64, type_name u32, value Value) ! {
	typ := e.memory_type(type_name)
	size := e.sizeof_type_name(typ)
	memory_check(allocation, offset, size)!
	// Allocations are owned by the evaluator; pointer aliases must update the same storage.
	mut storage := unsafe { allocation }
	mut enclosing_objects := []MemoryObjectEntry{}
	preserve_enclosing := value is StructValue || value is string
		|| (value is ArrayValue && is_fixed_array_type_name(typ))
	// Keep enclosing aggregates coherent when a field is changed through an alias.
	for at in memory_object_offsets(storage, offset, size) {
		object := storage.objects[at] or { continue }
		if at < offset + size && offset < at + object.size {
			if updated := e.memory_patch_object(object.value, object.typ, offset - at, typ, value) {
				patched := MemoryObject{ ...object, value: updated }
				storage.objects[at] = patched
				if preserve_enclosing && at <= offset && offset + size <= at + object.size {
					enclosing_objects << MemoryObjectEntry{ offset: at, object: patched }
				}
			} else {
				storage.objects.delete(at)
			}
		}
	}
	if value is StructValue {
		for field in e.struct_fields(typ) {
			at, field_type := e.memory_field(typ, field.name)!
			e.memory_write_value(allocation, offset + at, field_type, value.fields[field.name] or { void_value() })!
		}
	} else if value is ArrayValue && is_fixed_array_type_name(typ) {
		elem_type := fixed_array_elem_type_name(typ)
		elem_size := e.sizeof_type_name(elem_type)
		for i in 0 .. value.array_len() {
			e.memory_write_value(allocation, offset + i * elem_size, elem_type, e.array_element_value(value, i)!)!
		}
	} else if value is string {
		length_offset, literal_offset := e.memory_string_offsets()
		pointer := e.string_reference(value)
		e.memory_write_value(allocation, offset, flat.source_type_voidptr, pointer)!
		e.memory_write_value(allocation, offset + length_offset, flat.source_type_int, Value(i64(value.len)))!
		e.memory_write_value(allocation, offset + literal_offset, flat.source_type_int, Value(e.string_literal_flag(value)))!
	} else if value is ReferenceValue || value is i64 || value is EnumValue || value is bool || value is f64 {
		mut bits := u64(0)
		if value is f64 {
			bits = if typ == flat.source_type_f32 {
				u64(math.f32_bits(f32(value)))
			} else {
				math.f64_bits(value)
			}
		} else {
			bits = u64(e.value_as_int(value)!)
		}
		for i := i64(0); i < size && i < 8; i++ {
			memory_put_byte(mut storage, offset + i, u8(bits >> u64(i * 8)))
		}
		return
	}
	memory_store_object(mut storage, offset, MemoryObject{ typ: typ, size: size, value: value })
	// Component writes may invalidate a string or aggregate while serializing its
	// header or fields. The complete typed write has already updated these enclosing
	// objects correctly. Restore them only after every component has been written.
	// Independent partial/raw writes still perform their usual overlap invalidation.
	for entry in enclosing_objects { memory_store_object(mut storage, entry.offset, entry.object) }
}

fn (e &Eval) reference_string_length(reference ReferenceValue) !i64 {
	if is_nil_reference(reference) {
		return reference_error('v.eval: cannot read a nil string pointer')
	}
	mut length := i64(0)
	for e.reference_byte(reference, length)! != 0 { length++ }
	return length
}

fn (e &Eval) reference_string_bytes(reference ReferenceValue, length i64) ![]u8 {
	if length < -1 { return reference_error('v.eval: invalid string length') }
	if is_nil_reference(reference) && length != 0 {
		return reference_error('v.eval: cannot read a nil string pointer')
	}
	mut bytes := []u8{}
	mut at := i64(0)
	for length < 0 || at < length {
		byte := e.reference_byte(reference, at)!
		if length < 0 && byte == 0 { break }
		bytes << byte
		at++
	}
	return bytes
}

fn (e &Eval) copied_reference_string(reference ReferenceValue, length i64) !string {
	bytes := e.reference_string_bytes(reference, length)!
	return bytes.bytestr()
}

fn (e &Eval) reference_string(reference ReferenceValue, length i64) !string {
	if is_nil_reference(reference) && length == 0 {
		// A zeroed native string has no buffer or borrowed view to retain.
		return string{ str: unsafe { nil }, len: 0, is_lit: 0 }
	}
	mut bytes := e.reference_string_bytes(reference, length)!
	length_bytes := bytes.len
	bytes << u8(0)
	// The string borrows our bounded, NUL-terminated byte array, retained by its view below.
	text := unsafe { tos(bytes.data, length_bytes) }
	mut state := e.memory
	if !isnil(reference.allocation) {
		ref := e.memory_flat_reference(reference)!
		mut allocation := ref.allocation
		allocation.string_views << MemoryStringView{ offset: ref.offset, bytes: bytes }
	} else if !is_nil_reference(reference) {
		state.managed_strings << ManagedMemoryString{ reference: reference, bytes: bytes }
	}
	state.strings['${uint(text.str)}:${text.len}'] = MemoryStringReference{ source: text, reference: reference }
	return text
}

fn (e &Eval) reference_string_with_flag(reference ReferenceValue, length i64, flag i64) !string {
	text := e.reference_string(reference, length)!
	return string{ str: text.str, len: text.len, is_lit: int(flag) }
}

fn (e &Eval) maybe_call_pointer_method(reference ReferenceValue, name string, args []Value) !MaybeValue {
	if name == 'cstring_to_vstring' {
		return MaybeValue{ found: true, value: Value(e.copied_reference_string(reference, -1)!) }
	}
	if name in ['vstring', 'vstring_with_len', 'vstring_literal', 'vstring_literal_with_len'] {
		length := if name.ends_with('_with_len') {
			e.value_as_int(args[0] or { return reference_error('v.eval: missing string length') })!
		} else {
			i64(-1)
		}
		return MaybeValue{
			found: true
			value: Value(e.reference_string_with_flag(reference, length, if name.starts_with('vstring_literal') {
				i64(1)
			} else {
				i64(0)
			})!)
		}
	}
	return MaybeValue{}
}

fn (mut e Eval) maybe_call_memory_builtin(module_name string, name string, args []Value) !MaybeValue {
	if module_name !in ['', 'main', 'builtin', 'C', e.current_module_name()] { return MaybeValue{} }
	if module_name !in ['builtin', 'C'] {
		owner := if module_name == '' { e.current_module_name() } else { module_name }
		if owner in e.functions && name in e.functions[owner] { return MaybeValue{} }
	}
	if name !in ['malloc', 'malloc_noscan', 'malloc_uncollectable', 'vcalloc', 'vcalloc_noscan',
		'calloc', 'realloc', 'realloc_data', 'free', 'vmemcpy', 'memcpy', 'vmemmove', 'memmove',
		'vmemset', 'memset', 'vmemcmp', 'memcmp', 'memchr', 'strdup', 'memdup', 'memdup_noscan',
		'strlen', 'tos', 'tos2', 'tos3', 'tos4', 'tos5', 'tos_clone', 'cstring_to_vstring'] {
		return MaybeValue{}
	}
	if e.comptime_mode {
		return error('vmeta: pointer operations are not available at compile time')
	}
	if name in ['malloc', 'malloc_noscan', 'malloc_uncollectable', 'vcalloc', 'vcalloc_noscan',
		'calloc'] {
		mut size := e.value_as_int(args[0] or { return reference_error('v.eval: missing allocation size') })!
		if name == 'calloc' {
			item_size := e.value_as_int(args[1] or { return reference_error('v.eval: missing allocation item size') })!
			if size < 0 || item_size < 0 || (item_size != 0 && size > (i64(1) << 40) / item_size) {
				return reference_error('v.eval: invalid allocation size')
			}
			size *= item_size
		}
		return MaybeValue{ found: true, value: e.memory_allocate(size)! }
	}
	pointer := args[0] or { return reference_error('v.eval: memory operation expects a pointer') }
	if pointer !is ReferenceValue {
		return reference_error('v.eval: memory operation expects a pointer')
	}
	if name in ['tos', 'tos2', 'tos3', 'tos4', 'tos5', 'tos_clone', 'cstring_to_vstring'] {
		if name in ['tos4', 'tos5'] && is_nil_reference(pointer) {
			return MaybeValue{ found: true, value: Value('') }
		}
		length := if name == 'tos' {
			e.value_as_int(args[1] or { return reference_error('v.eval: missing string length') })!
		} else {
			i64(-1)
		}
		text := if name in ['tos_clone', 'cstring_to_vstring'] {
			e.copied_reference_string(pointer, length)!
		} else {
			e.reference_string(pointer, length)!
		}
		return MaybeValue{ found: true, value: Value(text) }
	}
	if name == 'strlen' {
		return MaybeValue{ found: true, value: Value(e.reference_string_length(pointer)!) }
	}
	if name == 'strdup' {
		length := e.reference_string_length(pointer)!
		duplicate := e.memory_allocate(length + 1)!
		e.memory_copy(duplicate, pointer, length)!
		return MaybeValue{ found: true, value: duplicate }
	}
	if name in ['memdup', 'memdup_noscan'] {
		length := e.value_as_int(args[1] or { return reference_error('v.eval: missing copy length') })!
		duplicate := e.memory_allocate(length)!
		e.memory_copy(duplicate, pointer, length)!
		return MaybeValue{ found: true, value: duplicate }
	}
	if name == 'free' {
		if !is_nil_reference(pointer) {
			if isnil(pointer.allocation) || pointer.offset != 0 || pointer.steps.len != 0 {
				return reference_error('v.eval: free expects an allocation base')
			}
			mut allocation := pointer.allocation
			if allocation.string_literal {
				return reference_error('v.eval: cannot free immutable string storage')
			}
			memory_check(allocation, 0, 0)!
			allocation.freed = true
			allocation.pages.clear()
			allocation.objects.clear()
			allocation.object_pages.clear()
		}
		return MaybeValue{ found: true, value: void_value() }
	}
	if name in ['realloc', 'realloc_data'] {
		size := e.value_as_int(args[if name == 'realloc_data' { 2 } else { 1 }] or { return reference_error('v.eval: missing reallocation size') })!
		new_pointer := e.memory_allocate(size)!
		if !is_nil_reference(pointer) {
			if isnil(pointer.allocation) || pointer.offset != 0 || pointer.steps.len != 0 {
				return reference_error('v.eval: realloc expects an allocation base')
			}
			if pointer.allocation.string_literal {
				return reference_error('v.eval: cannot reallocate immutable string storage')
			}
			memory_check(pointer.allocation, 0, 0)!
			old_size := if name == 'realloc_data' {
				e.value_as_int(args[1])!
			} else {
				pointer.allocation.size
			}
			memory_check(pointer.allocation, 0, old_size)!
			e.memory_copy(new_pointer, pointer, if size < old_size { size } else { old_size })!
			mut old := pointer.allocation
			old.freed = true
		}
		return MaybeValue{ found: true, value: new_pointer }
	}
	length := e.value_as_int(args[2] or { return reference_error('v.eval: missing memory operation length') })!
	if length < 0 { return reference_error('v.eval: invalid memory operation length') }
	if name == 'memchr' {
		needle := u8(e.value_as_int(args[1])!)
		for i := i64(0); i < length; i++ {
			if e.reference_byte(pointer, i)! == needle {
				if !isnil(pointer.allocation) {
					ref := e.memory_flat_reference(pointer)!
					return MaybeValue{
						found: true
						value: ReferenceValue{
							...ref
							type_name:    flat.source_type_voidptr
							storage_type: flat.source_type_composition_one(.pointer, flat.source_type_u8)
							offset:       ref.offset + i
						}
					}
				}
				if e.sizeof_type_name(e.reference_pointee_type(pointer)) != 1 {
					return reference_error('v.eval: byte search requires byte-addressable storage')
				}
				return MaybeValue{ found: true, value: e.reference_offset(pointer, i)! }
			}
		}
		return MaybeValue{ found: true, value: ReferenceValue{ type_name: flat.source_type_voidptr } }
	}
	if name in ['memset', 'vmemset'] {
		e.memory_fill(pointer, u8(e.value_as_int(args[1])!), length)!
		return MaybeValue{ found: true, value: pointer }
	}
	source := args[1]
	if source !is ReferenceValue {
		return reference_error('v.eval: memory operation expects a source pointer')
	}
	if name in ['memcmp', 'vmemcmp'] {
		for i := i64(0); i < length; i++ {
			left := e.reference_byte(pointer, i)!
			right := e.reference_byte(source, i)!
			if left != right {
				return MaybeValue{ found: true, value: Value(i64(left) - i64(right)) }
			}
		}
		return MaybeValue{ found: true, value: Value(i64(0)) }
	}
	e.memory_copy(pointer, source, length)!
	return MaybeValue{ found: true, value: pointer }
}

fn (e &Eval) reference_byte(reference ReferenceValue, offset i64) !u8 {
	if !isnil(reference.allocation) {
		ref := e.memory_flat_reference(reference)!
		memory_check(ref.allocation, ref.offset + offset, 1)!
		return memory_byte(ref.allocation, ref.offset + offset)
	}
	view := ReferenceValue{ ...reference, offset: reference.offset + offset }
	base, remainder := e.managed_memory_location(view, 1)!
	value := e.reference_read(base)!
	if value is i64 || value is EnumValue || value is ReferenceValue || value is bool {
		return u8(u64(e.value_as_int(value)!) >> u64(remainder * 8))
	}
	buffer := e.memory_export(view, 1)!
	return memory_byte(buffer.allocation, buffer.offset)
}

fn (mut e Eval) reference_write_byte(reference ReferenceValue, offset i64, byte u8) ! {
	if !isnil(reference.allocation) {
		ref := e.memory_flat_reference(reference)!
		if ref.allocation.readonly {
			return reference_error('v.eval: cannot write immutable string storage')
		}
		memory_check(ref.allocation, ref.offset + offset, 1)!
		mut allocation := ref.allocation
		for at in memory_object_offsets(allocation, ref.offset + offset, 1) {
			object := allocation.objects[at] or { continue }
			if at <= ref.offset + offset && ref.offset + offset < at + object.size {
				allocation.objects.delete(at)
			}
		}
		memory_put_byte(mut allocation, ref.offset + offset, byte)
		return
	}
	view := ReferenceValue{ ...reference, offset: reference.offset + offset }
	base, remainder := e.managed_memory_location(view, 1)!
	value := e.reference_read(base)!
	if value is i64 || value is EnumValue || value is ReferenceValue || value is bool {
		old := u64(e.value_as_int(value)!)
		shift := u64(remainder * 8)
		e.reference_write(base, Value(i64((old & ~(u64(255) << shift)) | (u64(byte) << shift))))!
		return
	}
	buffer := e.memory_export(view, 1)!
	e.reference_write_byte(buffer, 0, byte)!
	e.memory_import(view, buffer, 1)!
}

fn (mut e Eval) memory_fill(reference ReferenceValue, byte u8, length i64) ! {
	if length == 0 { return }
	if isnil(reference.allocation) {
		buffer := e.memory_export(reference, length)!
		e.memory_fill(buffer, byte, length)!
		e.memory_import(reference, buffer, length)!
		return
	}
	if !isnil(reference.allocation) && byte == 0 {
		ref := e.memory_flat_reference(reference)!
		memory_check(ref.allocation, ref.offset, length)!
		if ref.allocation.readonly {
			return reference_error('v.eval: cannot write immutable string storage')
		}
		mut allocation := ref.allocation
		if ref.offset == 0 && length == allocation.size {
			allocation.pages.clear()
			allocation.objects.clear()
			allocation.object_pages.clear()
			for view in allocation.string_views {
				// Borrowed strings retain a bounded view of the same simulated allocation.
				mut bytes := unsafe { view.bytes }
				for i in 0 .. bytes.len - 1 { bytes[i] = 0 }
			}
			return
		}
	}
	for i := i64(0); i < length; i++ { e.reference_write_byte(reference, i, byte)! }
}

fn (e &Eval) memory_export(reference ReferenceValue, length i64) !ReferenceValue {
	if !isnil(reference.allocation) { return e.memory_flat_reference(reference)! }
	base, remainder := e.managed_memory_location(reference, length)!
	size := e.sizeof_type_name(e.reference_pointee_type(base))
	// Serialization buffers never escape, so they need no interpreted address or registry entry.
	buffer := ReferenceValue{
		type_name:  flat.source_type_voidptr
		allocation: &MemoryAllocation{ size: sizeof_aligned_size(remainder + length, size) }
		offset:     remainder
	}
	for at := i64(0); at < remainder + length; at += size {
		item := e.reference_offset(base, at / size)!
		e.memory_write_value(buffer.allocation, at, e.reference_pointee_type(item), e.reference_read(item)!)!
	}
	return buffer
}

fn (mut e Eval) memory_import(reference ReferenceValue, source ReferenceValue, length i64) ! {
	base, remainder := e.managed_memory_location(reference, length)!
	size := e.sizeof_type_name(e.reference_pointee_type(base))
	for at := i64(0); at < remainder + length; at += size {
		item := e.reference_offset(base, at / size)!
		e.reference_write(item, e.memory_read_value(source.allocation, source.offset - remainder + at, e.reference_pointee_type(item))!)!
	}
}

fn (mut e Eval) memory_copy(destination ReferenceValue, source ReferenceValue, length i64) ! {
	if length == 0 { return }
	input := e.memory_export(source, length)!
	output := e.memory_export(destination, length)!
	memory_check(input.allocation, input.offset, length)!
	memory_check(output.allocation, output.offset, length)!
	if output.allocation.readonly {
		return reference_error('v.eval: cannot write immutable string storage')
	}
	// Snapshot first so overlapping memmove retains the original source bytes and objects.
	mut bytes := []u8{cap: int(length)}
	for i := i64(0); i < length; i++ { bytes << memory_byte(input.allocation, input.offset + i) }
	mut objects := map[i64]MemoryObject{}
	for at, object in input.allocation.objects {
		if at >= input.offset && at + object.size <= input.offset + length {
			objects[output.offset + at - input.offset] = object
		}
	}
	mut allocation := output.allocation
	for at, object in allocation.objects {
		if at < output.offset + length && output.offset < at + object.size {
			allocation.objects.delete(at)
		}
	}
	for i, byte in bytes { memory_put_byte(mut allocation, output.offset + i, byte) }
	for at, object in objects { memory_store_object(mut allocation, at, object) }
	if isnil(destination.allocation) { e.memory_import(destination, output, length)! }
}

fn (e &Eval) native_read_bytes(value Value, count int) ![]u8 {
	if count < 0 { return reference_error('v.eval: invalid byte count') }
	if value !is ReferenceValue { return reference_error('v.eval: byte buffer expects a pointer') }
	mut bytes := []u8{cap: count}
	for i in 0 .. count { bytes << e.reference_byte(value, i)! }
	return bytes
}

fn (mut e Eval) native_write_bytes(value Value, bytes []u8) ! {
	if value !is ReferenceValue { return reference_error('v.eval: byte buffer expects a pointer') }
	for i, byte in bytes { e.reference_write_byte(value, i, byte)! }
}

fn (e &Eval) memory_patch_object(value Value, typ u32, offset i64, target_type u32, replacement Value) ?Value {
	if offset == 0 && e.memory_type(typ) == e.memory_type(target_type) { return replacement }
	if offset < 0 { return none }
	if value is StructValue {
		for field in e.struct_fields(typ) {
			at, field_type := e.memory_field(typ, field.name) or { return none }
			if offset >= at && offset < at + e.sizeof_type_name(field_type) {
				previous := value.fields[field.name] or { return none }
				updated := e.memory_patch_object(previous, field_type, offset - at, target_type, replacement) or { return none }
				mut fields := value.fields.clone()
				fields[field.name] = updated
				return Value(StructValue{ ...value, fields: fields })
			}
		}
	}
	if value is ArrayValue && is_fixed_array_type_name(typ) {
		elem_type := fixed_array_elem_type_name(typ)
		size := e.sizeof_type_name(elem_type)
		if size <= 0 || offset / size >= value.values.len { return none }
		idx := int(offset / size)
		updated := e.memory_patch_object(value.values[idx], elem_type, offset % size, target_type, replacement) or { return none }
		// This is the cached memory object, whose aliases share the same backing allocation.
		mut values := unsafe { value.values }
		values[idx] = updated
		return Value(ArrayValue{ ...value, values: values })
	}
	return none
}

fn (e &Eval) memory_object_value(value Value, typ u32, offset i64, target_type u32) ?Value {
	if offset == 0 && e.memory_type(typ) == e.memory_type(target_type) { return value }
	if offset < 0 { return none }
	if value is StructValue {
		for field in e.struct_fields(typ) {
			at, field_type := e.memory_field(typ, field.name) or { return none }
			if offset >= at && offset < at + e.sizeof_type_name(field_type) {
				previous := value.fields[field.name] or { return none }
				return e.memory_object_value(previous, field_type, offset - at, target_type)
			}
		}
	}
	if value is ArrayValue && is_fixed_array_type_name(typ) {
		elem_type := fixed_array_elem_type_name(typ)
		size := e.sizeof_type_name(elem_type)
		if size <= 0 || offset / size >= value.values.len { return none }
		return e.memory_object_value(value.values[int(offset / size)], elem_type, offset % size, target_type)
	}
	return none
}

fn (e &Eval) reference_difference(left ReferenceValue, right ReferenceValue) !i64 {
	if is_nil_reference(left) || is_nil_reference(right) {
		return reference_error('v.eval: pointer subtraction requires live storage')
	}
	if !isnil(left.allocation) || !isnil(right.allocation) {
		if left.allocation != right.allocation {
			return reference_error('v.eval: pointer subtraction requires the same allocation')
		}
		left_ref := e.memory_flat_reference(left)!
		right_ref := e.memory_flat_reference(right)!
		memory_check(left_ref.allocation, left_ref.offset, 0)!
		memory_check(right_ref.allocation, right_ref.offset, 0)!
		size := e.sizeof_type_name(e.reference_pointee_type(left_ref))
		if size <= 0 || size != e.sizeof_type_name(e.reference_pointee_type(right_ref))
			|| (left_ref.offset - right_ref.offset) % size != 0 {
			return reference_error('v.eval: incompatible pointer subtraction')
		}
		return (left_ref.offset - right_ref.offset) / size
	}
	if e.references_equal(left, right) { return 0 }
	left_type := e.managed_storage_type(left)
	right_type := e.managed_storage_type(right)
	size := e.sizeof_type_name(e.reference_pointee_type(left))
	if size <= 0 || size != e.sizeof_type_name(e.reference_pointee_type(right))
		|| e.memory_type(left_type) != e.memory_type(right_type) {
		return reference_error('v.eval: incompatible pointer subtraction')
	}
	e.managed_memory_location(left, 0)!
	e.managed_memory_location(right, 0)!
	left_location := ReferenceValue{ ...left, offset: 0 }
	right_location := ReferenceValue{ ...right, offset: 0 }
	if e.references_equal(left_location, right_location) {
		difference := left.offset - right.offset
		if difference % size != 0 {
			return reference_error('v.eval: incompatible pointer subtraction')
		}
		return difference / size
	}
	if left.cell == right.cell && left.steps.len > 0 && left.steps.len == right.steps.len {
		l := left.steps.last()
		r := right.steps.last()
		if l.kind == .index && r.kind == .index {
			left_base := ReferenceValue{ ...left, steps: left.steps[..left.steps.len - 1], offset: 0 }
			right_base := ReferenceValue{ ...right, steps: right.steps[..right.steps.len - 1], offset: 0 }
			if e.references_equal(left_base, right_base) {
				difference := (e.value_as_int(l.index)! - e.value_as_int(r.index)!) * e.sizeof_type_name(left_type) + left.offset - right.offset
				if difference % size != 0 {
					return reference_error('v.eval: incompatible pointer subtraction')
				}
				return difference / size
			}
		}
	}
	return reference_error('v.eval: pointer subtraction requires the same allocation')
}

fn (e &Eval) reference_compare(left ReferenceValue, right ReferenceValue) !int {
	difference := e.reference_difference(left, right)!
	return if difference < 0 {
		-1
	} else if difference > 0 {
		1
	} else {
		0
	}
}

fn (e &Eval) refresh_managed_memory_strings(cell &ReferenceCell) ! {
	for view in e.memory.managed_strings {
		if view.reference.cell != cell { continue }
		// Each view owns this bounded host buffer; only its simulated source can change it.
		mut bytes := unsafe { view.bytes }
		for i in 0 .. bytes.len - 1 { bytes[i] = e.reference_byte(view.reference, i)! }
	}
}

fn (e &Eval) native_string_from_fields(value StructValue) !string {
	pointer := value.fields['str'] or { Value(ReferenceValue{ type_name: flat.source_type_composition_one(.pointer, flat.source_type_u8) }) }
	if pointer !is ReferenceValue {
		return reference_error('v.eval: string storage expects a pointer')
	}
	length := e.value_as_int(value.fields['len'] or { Value(i64(0)) })!
	literal := e.value_as_int(value.fields['is_lit'] or { Value(i64(0)) })!
	return e.reference_string_with_flag(pointer, length, literal)
}

fn memory_object_offsets(allocation &MemoryAllocation, offset i64, size i64) []i64 {
	first_page := offset / memory_page_size
	last_page := (offset + if size > 0 { size - 1 } else { i64(0) }) / memory_page_size
	if first_page == last_page { return allocation.object_pages[first_page] or { []i64{} } }
	mut offsets := []i64{}
	mut seen := map[i64]bool{}
	for page := first_page; page <= last_page; page++ {
		for at in allocation.object_pages[page] or { []i64{} } {
			if at !in seen {
				offsets << at
				seen[at] = true
			}
		}
	}
	return offsets
}

fn memory_store_object(mut allocation MemoryAllocation, offset i64, object MemoryObject) {
	previous := allocation.objects[offset] or { MemoryObject{} }
	allocation.objects[offset] = object
	if previous.size == object.size && previous.typ != 0 { return }
	first_page := offset / memory_page_size
	last_page := (offset + if object.size > 0 { object.size - 1 } else { i64(0) }) / memory_page_size
	for page := first_page; page <= last_page; page++ {
		mut offsets := allocation.object_pages[page] or { []i64{} }
		if offset !in offsets {
			offsets << offset
			allocation.object_pages[page] = offsets
		}
	}
}
