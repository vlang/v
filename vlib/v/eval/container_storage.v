module eval

import v.flat

// Array headers may be rebound or resized while references still address their old buffer.
struct ArrayStorage {
mut:
	cell          &ReferenceCell = unsafe { nil }
	capacity      int
	sparse_values map[int]Value
}

struct MapStorage {
mut:
	initialized bool
	entries     []MapEntry
	index       map[string]int
	index_ready bool
}

// Array cloning follows nested dynamic arrays, while inline aggregates retain
// value semantics and their dynamic fields retain shared storage.
fn (e &Eval) array_clone(receiver ArrayValue) !ArrayValue {
	if receiver.packed_type != 0 {
		return ArrayValue{ ...receiver, packed_data: receiver.packed_data.clone() }
	}
	mut values := e.array_values(receiver)!.clone()
	for i, value in values {
		values[i] = if value is ArrayValue && !value.is_fixed {
			Value(e.array_clone(value)!)
		} else {
			e.copy_inline_value(value)!
		}
	}
	return ArrayValue{
		elem_type_name: receiver.elem_type_name
		values:         values
		is_fixed:       receiver.is_fixed
	}
}

// Fixed arrays and structs are part of the surrounding allocation. Dynamic
// arrays and maps only copy their headers here, retaining their backing storage.
fn (e &Eval) copy_inline_value(value Value) !Value {
	match value {
		ArrayValue {
			if !value.is_fixed { return value }
			if value.packed_type != 0 { return e.array_clone(value)! }
			mut values := e.array_values(value)!.clone()
			for i, item in values { values[i] = e.copy_inline_value(item)! }
			return ArrayValue{
				elem_type_name: value.elem_type_name
				values:         values
				is_fixed:       true
			}
		}
		StructValue {
			mut fields := value.fields.clone()
			for name, field in fields { fields[name] = e.copy_inline_value(field)! }
			return StructValue{ ...value, fields: fields }
		}
		else { return value }
	}
}

fn (e &Eval) clone_storage_value(value Value) !Value {
	match value {
		ArrayValue {
			if value.packed_type != 0 { return e.array_clone(value)! }
			mut values := []Value{cap: value.array_len()}
			for item in e.array_values(value)! { values << e.clone_storage_value(item)! }
			return ArrayValue{
				elem_type_name: value.elem_type_name
				values:         values
				is_fixed:       value.is_fixed
			}
		}
		MapValue {
			mut result := MapValue{
				key_type_name:   value.key_type_name
				value_type_name: value.value_type_name
				default_value:   value.default_value
			}
			for entry in value.map_entries() {
				result = e.map_set_value(result, entry.key, e.clone_storage_value(entry.value)!)
			}
			return result
		}
		StructValue {
			mut fields := map[string]Value{}
			for name, field in value.fields { fields[name] = e.clone_storage_value(field)! }
			return StructValue{ ...value, fields: fields }
		}
		SumValue {
			return SumValue{ ...value, payload: new_value_reference(e.clone_storage_value(value.payload)!) }
		}
		InterfaceValue {
			return InterfaceValue{ ...value, payload: new_value_reference(e.clone_storage_value(value.payload)!) }
		}
		else { return value }
	}
}

fn (receiver ArrayValue) array_storage_cell() &ReferenceCell {
	mut storage := receiver.storage
	if isnil(storage.cell) {
		if storage.capacity < receiver.values.cap { storage.capacity = receiver.values.cap }
		storage.cell = &ReferenceCell{ value: Value(receiver) }
	}
	return storage.cell
}

// A managed backing allocation can reserve many elements without reserving host Value slots.
// Pointer indices are absolute within that allocation; normal array indexing still uses len.
fn (receiver ArrayValue) array_storage_capacity() int {
	if receiver.is_fixed { return receiver.array_len() }
	if receiver.has_native_data { return receiver.native_cap }
	return if receiver.storage.capacity > receiver.values.cap {
		receiver.storage.capacity
	} else {
		receiver.values.cap
	}
}

fn (receiver ArrayValue) array_storage_backing() ArrayValue {
	if !isnil(receiver.storage.cell) {
		backing := receiver.storage.cell.value
		if backing is ArrayValue && !backing.has_native_data { return backing }
	}
	return receiver
}

fn (e &Eval) array_storage_element_value(receiver ArrayValue, index int) !Value {
	if receiver.has_native_data {
		if index < 0 || index >= receiver.native_cap {
			return reference_error('v.eval: array pointer index out of bounds')
		}
		return e.reference_read(e.reference_offset(receiver.native_data, index)!)
	}
	backing := receiver.array_storage_backing()
	if index < 0 || index >= backing.array_storage_capacity() {
		return reference_error('v.eval: array pointer index out of bounds')
	}
	if index < backing.values.len { return backing.values[index] }
	mut storage := backing.storage
	if value := storage.sparse_values[index] { return value }
	mut context := *e
	value := context.zero_value_for_type_name(backing.elem_type_name)!
	// Preserve aggregate identity after a default slot has been observed through a pointer.
	storage.sparse_values[index] = value
	return value
}

fn (mut e Eval) set_array_storage_element_value(receiver ArrayValue, index int, value Value) !ArrayValue {
	if receiver.has_native_data {
		if index < 0 || index >= receiver.native_cap {
			return reference_error('v.eval: array pointer index out of bounds')
		}
		e.reference_write(e.reference_offset(receiver.native_data, index)!,
			e.adapt_value_to_type_name(value, receiver.elem_type_name))!
		return receiver
	}
	mut backing := receiver.array_storage_backing()
	if index < 0 || index >= backing.array_storage_capacity() {
		return reference_error('v.eval: array pointer index out of bounds')
	}
	adapted := e.adapt_value_to_type_name(value, backing.elem_type_name)
	if index < backing.values.len {
		// The interpreter owns this allocation; all headers intentionally share these slots.
		unsafe { backing.values[index] = adapted }
	} else {
		mut storage := backing.storage
		storage.sparse_values[index] = adapted
	}
	return backing
}

fn (e &Eval) array_with_capacity(elem_type_name u32, values []Value, capacity int) !ArrayValue {
	mut backing := ArrayValue{
		elem_type_name: elem_type_name
		values:         values
		storage:        &ArrayStorage{ capacity: capacity }
	}
	if capacity <= values.len { return backing }
	if e.comptime_mode {
		mut reserved := []Value{cap: capacity}
		reserved << values
		backing.values = reserved
		return backing
	}
	return ArrayValue{
		...backing
		has_native_data: true
		native_data:     e.array_data_reference(backing)!
		native_len:      values.len
		native_cap:      capacity
	}
}

fn (mut receiver ArrayValue) refresh_array_storage(previous_data voidptr) {
	if receiver.values.data != previous_data {
		receiver.storage = &ArrayStorage{ capacity: receiver.values.cap }
		receiver.offset = 0
	} else if !isnil(receiver.storage.cell) && receiver.offset == 0 {
		mut cell := receiver.storage.cell
		if cell.value is ArrayValue && cell.value.values.len > receiver.values.len {
			return
		}
		cell.value = receiver
	}
}

fn (receiver MapValue) map_storage() &MapStorage {
	mut storage := receiver.storage
	if !storage.initialized {
		storage.initialized = true
		for entry in receiver.entries {
			storage.entries << MapEntry{
				key:   entry.key
				value: entry.value
				cell:  &ReferenceCell{ value: entry.value }
			}
		}
	}
	return storage
}

fn map_entry_value(entry MapEntry) Value {
	return if isnil(entry.cell) { entry.value } else { entry.cell.value }
}

fn (e &Eval) map_key_index(key Value) ?string {
	return match key {
		string { 's:${key}' }
		i64 { 'i:${key}' }
		EnumValue { 'e:${e.normalize_type_name(key.type_name)}:${key.value}' }
		bool { 'b:${key}' }
		ReferenceValue { 'p:${e.reference_address(key) or { return none }}' }
		else { return none }
	}
}

fn (e &Eval) indexed_map_storage(receiver MapValue) &MapStorage {
	mut storage := receiver.map_storage()
	if !storage.index_ready {
		storage.index_ready = true
		for i, entry in storage.entries {
			if key := e.map_key_index(entry.key) { storage.index[key] = i }
		}
	}
	return storage
}

fn (receiver MapValue) map_entries() []MapEntry {
	storage := receiver.map_storage()
	mut entries := []MapEntry{cap: storage.entries.len}
	for entry in storage.entries {
		entries << MapEntry{ ...entry, value: map_entry_value(entry) }
	}
	return entries
}

fn (mut e Eval) container_element_reference(container Value, index Value) !ReferenceValue {
	match container {
		ArrayValue {
			idx := int(e.value_as_int(index)!)
			if idx < 0 || idx >= container.array_len() {
				return reference_error('v.eval: array index out of bounds')
			}
			if container.has_native_data { return e.reference_offset(container.native_data, idx) }
			return ReferenceValue{
				type_name: flat.source_type_composition_one(.pointer, container.elem_type_name)
				cell:      container.array_storage_cell()
				steps:     [LvalueStep{ kind: .index, container: container, index: Value(i64(container.offset + idx)) }]
			}
		}
		MapValue {
			key := e.adapt_value_to_type_name(index, container.key_type_name)
			storage := e.indexed_map_storage(container)
			if encoded := e.map_key_index(key) {
				if entry_index := storage.index[encoded] {
					return ReferenceValue{
						type_name: flat.source_type_composition_one(.pointer, container.value_type_name)
						cell:      storage.entries[entry_index].cell
					}
				}
				return ReferenceValue{
					type_name: flat.source_type_composition_one(.pointer, container.value_type_name)
					cell:      &ReferenceCell{ value: e.clone_storage_value(container.default_value)! }
				}
			}
			for entry in storage.entries {
				if e.value_eq(entry.key, key) {
					return ReferenceValue{
						type_name: flat.source_type_composition_one(.pointer, container.value_type_name)
						cell:      entry.cell
					}
				}
			}
			return ReferenceValue{
				type_name: flat.source_type_composition_one(.pointer, container.value_type_name)
				cell:      &ReferenceCell{ value: e.clone_storage_value(container.default_value)! }
			}
		}
		else { return reference_error('v.eval: element reference expects an array or map') }
	}
}

fn (e &Eval) array_data_reference(receiver ArrayValue) !ReferenceValue {
	if e.comptime_mode {
		return error('vmeta: pointer operations are not available at compile time')
	}
	if receiver.has_native_data { return receiver.native_data }
	cell := receiver.array_storage_cell()
	return ReferenceValue{
		type_name: flat.source_type_composition_one(.pointer, receiver.elem_type_name)
		cell:      cell
		steps:     [LvalueStep{ kind: .index, container: receiver, index: Value(i64(receiver.offset)) }]
	}
}

fn (receiver ArrayValue) array_len() int {
	return if receiver.has_native_data || receiver.packed_type != 0 {
		receiver.native_len
	} else {
		receiver.values.len
	}
}

fn (receiver ArrayValue) array_cap() int {
	if receiver.packed_type != 0 { return receiver.native_len }
	return if receiver.has_native_data { receiver.native_cap } else { receiver.values.cap }
}

fn (e &Eval) array_element_value(receiver ArrayValue, index int) !Value {
	if index < 0 || index >= receiver.array_len() {
		return error('v.eval: array index out of bounds')
	}
	if receiver.has_native_data {
		return e.reference_read(e.reference_offset(receiver.native_data, index)!)
	}
	if receiver.packed_type != 0 { return receiver.packed_get(index) }
	return receiver.values[index]
}

// array_values returns the current elements of managed or native-backed storage.
// The returned header is a snapshot; use clone() when an independent copy is required.
pub fn (e &Eval) array_values(receiver ArrayValue) ![]Value {
	if !receiver.has_native_data && receiver.packed_type == 0 { return receiver.values }
	mut values := []Value{cap: receiver.native_len}
	for index in 0 .. receiver.native_len { values << e.array_element_value(receiver, index)! }
	return values
}

fn (e &Eval) array_header_field(receiver ArrayValue, field string) !Value {
	match field {
		'len' { return Value(i64(receiver.array_len())) }
		'cap' { return Value(i64(receiver.array_cap())) }
		'data' { return e.array_data_reference(receiver) }
		'offset' {
			return Value(i64(receiver.offset) * e.sizeof_type_name(receiver.elem_type_name))
		}
		'element_size' { return Value(e.sizeof_type_name(receiver.elem_type_name)) }
		'flags' {
			return EnumValue{ type_name: flat.source_type_id('ArrayFlags'), value: receiver.flags }
		}
		else { return error('v.eval: unsupported array header field `${field}`') }
	}
}

fn (e &Eval) array_from_header(header StructValue, type_name u32) !ArrayValue {
	if header.type_name !in [flat.source_type_id('array'), flat.source_type_id('builtin.array')] {
		return error('v.eval: expected an array header')
	}
	elem_type := e.qualify_nested_type_name(e.current_module_name(), flat.source_type_syntax(type_name).raw_base())
	length := int(e.value_as_int(header.fields['len'] or { Value(i64(0)) })!)
	capacity := int(e.value_as_int(header.fields['cap'] or { Value(i64(length)) })!)
	if length < 0 || capacity < length {
		return error('v.eval: invalid array header length or capacity')
	}
	data_value := header.fields['data'] or { ReferenceValue{} }
	if data_value !is ReferenceValue { return error('v.eval: array data must be a pointer') }
	data := ReferenceValue{ ...data_value, type_name: flat.source_type_composition_one(.pointer, elem_type) }
	flags := e.value_as_int(header.fields['flags'] or { Value(i64(0)) })!
	if !isnil(data.cell) && data.steps.len > 0 && data.steps.last().kind == .index {
		prefix := ReferenceValue{ ...data, steps: data.steps[..data.steps.len - 1] }
		backing := e.reference_read(prefix)!
		if backing is ArrayValue && !backing.has_native_data {
			start := int(e.value_as_int(data.steps.last().index)!)
			backing_capacity := backing.array_storage_capacity()
			if start < 0 || start > backing_capacity || capacity > backing_capacity - start {
				return error('v.eval: array header exceeds managed storage')
			}
			backing.array_storage_cell()
			return ArrayValue{
				elem_type_name:  elem_type
				has_native_data: true
				native_data:     data
				native_len:      length
				native_cap:      capacity
				storage:         backing.storage
				offset:          backing.offset + start
				flags:           flags
			}
		}
	}
	return ArrayValue{
		elem_type_name:  elem_type
		has_native_data: true
		native_data:     data
		native_len:      length
		native_cap:      capacity
		flags:           flags
	}
}

fn (e &Eval) array_to_header(receiver ArrayValue, original StructValue) !StructValue {
	mut fields := original.fields.clone()
	for field in ['data', 'len', 'cap', 'offset', 'element_size', 'flags'] {
		fields[field] = e.array_header_field(receiver, field)!
	}
	return StructValue{ ...original, fields: fields }
}

fn (e &Eval) set_array_header_field(receiver ArrayValue, field string, value Value) !ArrayValue {
	mut arr := receiver
	match field {
		'data' {
			if value !is ReferenceValue { return error('v.eval: array data must be a pointer') }
			arr.native_len = receiver.array_len()
			arr.native_cap = receiver.array_cap()
			arr.native_data = ReferenceValue{
				...value
				type_name: flat.source_type_composition_one(.pointer, receiver.elem_type_name)
			}
			arr.has_native_data = true
			arr.storage = &ArrayStorage{}
			arr.offset = 0
		}
		'len', 'cap' {
			count := int(e.value_as_int(value)!)
			if count < 0 { return error('v.eval: array size must not be negative') }
			if arr.has_native_data {
				if field == 'len' {
					if count > arr.native_cap {
						return error('v.eval: array length exceeds capacity')
					}
					arr.native_len = count
				} else {
					if count < arr.native_len {
						return error('v.eval: array capacity is below its length')
					}
					arr.native_cap = count
				}
			} else if (field == 'len' && count <= arr.values.cap)
				|| (field == 'cap' && count >= arr.values.len && count <= arr.values.cap) {
				arr.native_data = e.array_data_reference(arr)!
				arr.has_native_data = true
				arr.native_len = if field == 'len' { count } else { arr.values.len }
				arr.native_cap = if field == 'cap' { count } else { arr.values.cap }
			} else {
				return error('v.eval: resize an owned array through its methods')
			}
		}
		'flags' { arr.flags = e.value_as_int(value)! }
		'offset' {
			bytes := e.value_as_int(value)!
			size := e.sizeof_type_name(receiver.elem_type_name)
			if bytes < 0 || size <= 0 || bytes % size != 0 {
				return error('v.eval: invalid array offset')
			}
			arr.offset = int(bytes / size)
		}
		else { return error('v.eval: cannot assign array header field `${field}`') }
	}
	return arr
}

// entries_snapshot returns the current map entries, including writes through element references.
pub fn (receiver &MapValue) entries_snapshot() []MapEntry {
	return receiver.map_entries()
}

fn (mut e Eval) append_array_values(receiver ArrayValue, values []Value) !ArrayValue {
	new_length := i64(receiver.array_len()) + values.len
	if new_length > 2147483647 || (e.comptime_mode && u64(new_length) > e.comptime_limit) {
		return error('v.eval: array allocation exceeds the supported limit')
	}
	mut arr := receiver
	if arr.has_native_data {
		if new_length <= arr.native_cap {
			for i, item in values {
				e.reference_write(e.reference_offset(arr.native_data, arr.native_len + i)!,
					e.adapt_value_to_type_name(item, arr.elem_type_name))!
			}
			arr.native_len = int(new_length)
			return arr
		}
		if arr.flags & 4 != 0 { return error('v.eval: cannot grow an array with the nogrow flag') }
		arr = ArrayValue{ elem_type_name: receiver.elem_type_name, values: e.array_values(receiver)! }
	}
	previous_data := arr.values.data
	for item in values { arr.values << e.adapt_value_to_type_name(item, arr.elem_type_name) }
	arr.refresh_array_storage(previous_data)
	return arr
}

fn is_array_mutating_method(name string) bool {
	return name in ['clear', 'trim', 'delete', 'delete_many', 'delete_last', 'pop', 'pop_left',
		'insert', 'prepend', 'reverse_in_place', 'grow_len', 'grow_cap', 'ensure_cap', 'reset',
		'free', 'push_many']
}

fn (mut e Eval) call_array_mutating_method(receiver ArrayValue, name string, args []Value) !MethodCallResult {
	if name == 'push_many' {
		if args.len != 2 { return error('v.eval: array.push_many expects a pointer and count') }
		count := e.value_as_int(args[1])!
		if count <= 0 { return MethodCallResult{ value: void_value(), receiver: receiver } }
		if count > 2147483647 || count + receiver.array_len() > 2147483647 {
			return error('v.eval: array allocation exceeds the supported limit')
		}
		pointer_type := flat.source_type_composition_one(.pointer, receiver.elem_type_name)
		pointer := e.cast_reference(args[0], pointer_type)! as ReferenceValue
		if is_nil_reference(pointer) {
			return MethodCallResult{ value: void_value(), receiver: receiver }
		}
		// Check the complete source extent before allocating the snapshot. Reading before
		// growth also keeps self-appends and overlapping borrowed buffers valid.
		e.reference_read(e.reference_offset(pointer, count - 1)!)!
		mut values := []Value{cap: int(count)}
		for i in 0 .. int(count) {
			values << e.reference_read(e.reference_offset(pointer, i)!)!
		}
		return MethodCallResult{
			value:            void_value()
			receiver_changed: true
			receiver:         e.append_array_values(receiver, values)!
		}
	}
	mut arr := receiver
	if arr.has_native_data {
		if name == 'trim' {
			count := int(e.value_as_int(args[0] or { return error('v.eval: array.trim expects a length') })!)
			if count < 0 { return error('v.eval: array length must not be negative') }
			if count < arr.native_len { arr.native_len = count }
			return MethodCallResult{ value: void_value(), receiver_changed: true, receiver: arr }
		}
		if name in ['clear', 'free'] {
			arr.native_len = 0
			return MethodCallResult{ value: void_value(), receiver_changed: true, receiver: arr }
		}
		if name == 'reset' {
			for i in 0 .. arr.native_len {
				e.reference_write(e.reference_offset(arr.native_data, i)!,
					e.zero_value_for_type_name(arr.elem_type_name)!)!
			}
			return MethodCallResult{ value: void_value(), receiver: arr }
		}
		if name in ['grow_len', 'grow_cap', 'ensure_cap'] {
			amount := int(e.value_as_int(args[0] or { return error('v.eval: array.${name} expects a size') })!)
			if amount < 0 { return error('v.eval: array size must not be negative') }
			base := if name == 'grow_len' {
				arr.native_len
			} else if name == 'grow_cap' {
				arr.native_cap
			} else {
				0
			}
			size := i64(base) + amount
			if size > 2147483647 {
				return error('v.eval: array allocation exceeds the supported limit')
			}
			if size <= arr.native_cap {
				if name == 'grow_len' { arr.native_len = int(size) }
				return MethodCallResult{ value: void_value(), receiver_changed: true, receiver: arr }
			}
			if arr.flags & 4 != 0 {
				return error('v.eval: cannot grow an array with the nogrow flag')
			}
			mut values := e.array_values(arr)!
			if name == 'grow_len' {
				for _ in 0 .. amount { values << e.zero_value_for_type_name(arr.elem_type_name)! }
			}
			grown := e.array_with_capacity(arr.elem_type_name, values, int(size))!
			return MethodCallResult{
				value:            void_value()
				receiver_changed: true
				receiver:         ArrayValue{ ...grown, flags: arr.flags }
			}
		}
		arr = ArrayValue{ elem_type_name: receiver.elem_type_name, values: e.array_values(receiver)! }
	}
	previous_data := arr.values.data
	mut result := void_value()
	match name {
		'clear', 'free' {
			arr.values.clear()
		}
		'trim' {
			count := int(e.value_as_int(args[0] or { return error('v.eval: array.trim expects a length') })!)
			if count < 0 { return error('v.eval: array length must not be negative') }
			arr.values.trim(count)
		}
		'delete', 'delete_many' {
			index := int(e.value_as_int(args[0] or { return error('v.eval: array.delete expects an index') })!)
			count := if name == 'delete_many' {
				int(e.value_as_int(args[1] or { return error('v.eval: array.delete_many expects a count') })!)
			} else {
				1
			}
			if index < 0 || count < 0 || i64(index) + count > arr.values.len {
				return error('v.eval: array deletion out of bounds')
			}
			arr.values.delete_many(index, count)
		}
		'pop', 'pop_left', 'delete_last' {
			if arr.values.len == 0 { return error('v.eval: array.${name} on empty array') }
			index := if name == 'pop_left' { 0 } else { arr.values.len - 1 }
			if name != 'delete_last' { result = arr.values[index] }
			arr.values.delete(index)
		}
		'insert', 'prepend' {
			index := if name == 'insert' {
				int(e.value_as_int(args[0] or { return error('v.eval: array.insert expects an index') })!)
			} else {
				0
			}
			value_index := if name == 'insert' { 1 } else { 0 }
			value := args[value_index] or { return error('v.eval: array.${name} expects a value') }
			if index < 0 || index > arr.values.len {
				return error('v.eval: array insertion out of bounds')
			}
			mut inserted := []Value{}
			if value is ArrayValue && e.type_name_matches(value.elem_type_name, arr.elem_type_name) {
				for item in e.array_values(value)! {
					inserted << e.adapt_value_to_type_name(item, arr.elem_type_name)
				}
			} else {
				inserted << e.adapt_value_to_type_name(value, arr.elem_type_name)
			}
			new_length := i64(arr.values.len) + inserted.len
			if new_length > 2147483647 || (e.comptime_mode && u64(new_length) > e.comptime_limit) {
				return error('v.eval: array allocation exceeds the supported limit')
			}
			arr.values.insert(index, inserted)
		}
		'reverse_in_place' {
			arr.values.reverse_in_place()
		}
		'grow_len', 'grow_cap', 'ensure_cap' {
			amount := int(e.value_as_int(args[0] or { return error('v.eval: array.${name} expects a size') })!)
			if amount < 0 { return error('v.eval: array size must not be negative') }
			base := if name == 'grow_len' {
				arr.values.len
			} else if name == 'grow_cap' {
				arr.values.cap
			} else {
				0
			}
			size := i64(base) + amount
			if size > 2147483647 || (e.comptime_mode && u64(size) > e.comptime_limit) {
				return error('v.eval: array allocation exceeds the supported limit')
			}
			if name == 'grow_len' {
				for _ in 0 .. amount {
					arr.values << e.zero_value_for_type_name(arr.elem_type_name)!
				}
			} else if size > arr.values.cap {
				grown := e.array_with_capacity(arr.elem_type_name, arr.values.clone(), int(size))!
				return MethodCallResult{
					value:            void_value()
					receiver_changed: true
					receiver:         ArrayValue{ ...grown, flags: arr.flags }
				}
			}
		}
		'reset' {
			for i in 0 .. arr.values.len {
				zero := e.zero_value_for_type_name(arr.elem_type_name)!
				// Runtime array operations intentionally write through shared headers.
				unsafe { arr.values[i] = zero }
			}
		}
		else { return error('v.eval: unsupported array method `${name}`') }
	}
	if receiver.has_native_data && arr.values.len <= receiver.native_cap {
		for i, item in arr.values {
			e.reference_write(e.reference_offset(receiver.native_data, i)!, item)!
		}
		return MethodCallResult{
			value:            result
			receiver_changed: true
			receiver:         ArrayValue{ ...receiver, native_len: arr.values.len }
		}
	}
	arr.refresh_array_storage(previous_data)
	return MethodCallResult{ value: result, receiver_changed: true, receiver: arr }
}

fn move_map_value(receiver MapValue) MethodCallResult {
	return MethodCallResult{
		value:            receiver
		receiver_changed: true
		receiver:         MapValue{
			key_type_name:   receiver.key_type_name
			value_type_name: receiver.value_type_name
			default_value:   receiver.default_value
		}
	}
}
