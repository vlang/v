module eval

import v.flat

@[heap]
struct RuntimeDirectoryStream {
	host_stream voidptr
	handle      ReferenceValue
mut:
	entry ReferenceValue
}

struct RuntimeDirectoryEntry {
	name       string
	kind       u8
	inode      u64
	offset     i64
	record_len u16
}

struct RuntimeDirectoryRead {
	found      bool
	entry      RuntimeDirectoryEntry
	error_code int
}

fn (mut e Eval) maybe_call_runtime_dirs_builtin(fn_name string, args []Value) !MaybeValue {
	if fn_name !in ['opendir', 'readdir', 'closedir'] { return MaybeValue{} }
	if e.comptime_mode {
		return error('vmeta: host directory operations are not available at compile time')
	}
	$if windows {
		return error('v.eval: POSIX directory streams are unavailable on Windows')
	}
	if args.len != 1 {
		return error('v.eval: C.${fn_name} expects one argument')
	}
	if fn_name == 'opendir' {
		path := e.runtime_native_cstring(args[0])!
		host_stream, error_code := runtime_directory_open(path)
		if isnil(host_stream) {
			e.runtime_os_errno = error_code
			return runtime_os_value(Value(ReferenceValue{ type_name: flat.source_type_id('&C.DIR') }))
		}
		allocation := e.memory_allocate(1) or {
			runtime_directory_close(host_stream)
			return err
		}
		handle := ReferenceValue{ ...allocation, type_name: flat.source_type_id('&C.DIR') }
		mut storage := handle.allocation
		storage.readonly = true
		e.runtime_os_dirs[storage.address] = &RuntimeDirectoryStream{
			host_stream: host_stream
			handle:      handle
		}
		return runtime_os_value(Value(handle))
	}
	stream := e.runtime_directory_stream(args[0])!
	if fn_name == 'closedir' {
		status, error_code := runtime_directory_close(stream.host_stream)
		if status != 0 { e.runtime_os_errno = error_code }
		e.runtime_directory_release(stream)
		e.runtime_os_dirs.delete(stream.handle.allocation.address)
		return runtime_os_value(Value(i64(status)))
	}
	read := runtime_directory_read(stream.host_stream)!
	if !read.found {
		if read.error_code != 0 { e.runtime_os_errno = read.error_code }
		return runtime_os_value(Value(ReferenceValue{ type_name: flat.source_type_id('&C.dirent') }))
	}
	return runtime_os_value(Value(e.runtime_directory_entry(stream, read.entry)!))
}

fn (e &Eval) runtime_directory_stream(value Value) !&RuntimeDirectoryStream {
	if value !is ReferenceValue {
		return reference_error('v.eval: directory operation requires an owned stream handle')
	}
	if isnil(value.allocation) || value.offset != 0 || value.steps.len != 0 {
		return reference_error('v.eval: invalid or closed directory stream')
	}
	stream := e.runtime_os_dirs[value.allocation.address] or {
		return reference_error('v.eval: invalid or closed directory stream')
	}
	if value.allocation != stream.handle.allocation || value.allocation.freed {
		return reference_error('v.eval: directory stream is not owned by this evaluator')
	}
	return stream
}

fn (mut e Eval) runtime_directory_entry(stream &RuntimeDirectoryStream, entry RuntimeDirectoryEntry) !ReferenceValue {
	typ := flat.source_type_id('C.dirent')
	if e.struct_info(typ).name == 0 {
		return error('v.eval: C.readdir requires the C.dirent declaration')
	}
	_, name_type := e.memory_field(typ, 'd_name')!
	if !is_fixed_array_type_name(name_type) {
		return error('v.eval: C.dirent.d_name must be a fixed byte array')
	}
	name_element := fixed_array_elem_type_name(name_type)
	capacity := e.sizeof_type_name(name_type)
	if e.sizeof_type_name(name_element) != 1 || capacity < 1 || capacity > 256
		|| entry.name.len >= capacity {
		return error('v.eval: directory entry name exceeds its declared buffer')
	}
	mut record := e.zero_value_for_type_name(typ)! as StructValue
	mut values := []Value{len: int(capacity), init: e.adapt_value_to_type_name(Value(i64(0)), name_element)}
	for index, byte in entry.name {
		values[index] = e.adapt_value_to_type_name(Value(i64(byte)), name_element)
	}
	record.fields['d_name'] = Value(ArrayValue{ elem_type_name: name_element, values: values, is_fixed: true })
	for field in e.struct_fields(typ) {
		value := match field.name {
			'd_type' { i64(entry.kind) }
			'd_ino' { i64(entry.inode) }
			'd_off', 'd_seekoff' { entry.offset }
			'd_reclen' { i64(entry.record_len) }
			'd_namlen' { i64(entry.name.len) }
			else { continue }
		}
		record.fields[field.name] = e.adapt_value_to_type_name(Value(value), field.typ)
	}
	// The registry owns this record; every alias must reuse the same entry storage.
	mut owned := unsafe { stream }
	if is_nil_reference(owned.entry) {
		allocation := e.memory_allocate(e.sizeof_type_name(typ))!
		owned.entry = ReferenceValue{ ...allocation, type_name: flat.source_type_composition_one(.pointer, typ) }
	}
	e.memory_write(owned.entry, Value(record))!
	return owned.entry
}

fn (e &Eval) runtime_directory_release(stream &RuntimeDirectoryStream) {
	mut handle := stream.handle.allocation
	handle.freed = true
	if !isnil(stream.entry.allocation) {
		mut entry := stream.entry.allocation
		entry.freed = true
		entry.pages.clear()
		entry.objects.clear()
		entry.object_pages.clear()
		entry.string_views.clear()
	}
}

// Release host streams on success, failure, explicit exit, and evaluator reuse.
fn (mut e Eval) close_runtime_os_dirs() {
	for _, stream in e.runtime_os_dirs {
		runtime_directory_close(stream.host_stream)
		e.runtime_directory_release(stream)
	}
	e.runtime_os_dirs.clear()
}
