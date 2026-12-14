module eval

import v.flat

#flag @VMODROOT/vlib/v/modulecache/file_metadata.o

fn C.v3_modulecache_file_metadata(&char, int, &u64, &u64, &u64, &u64, &u64, &u64, &u64) int

$if !windows {
	#flag @VMODROOT/vlib/v/bench/peak_rss.o

	fn C.v3_bench_peak_rss_kb() i64
}

// Decode only interpreter-owned memory before passing a native path to the host.
fn (e &Eval) runtime_native_cstring(value Value) !string {
	if value !is ReferenceValue { return reference_error('v.eval: native path expects a pointer') }
	mut bytes := []u8{}
	for index in 0 .. 1024 * 1024 {
		byte := e.reference_byte(value, i64(index))!
		if byte == 0 { return bytes.bytestr() }
		bytes << byte
	}
	return reference_error('v.eval: native path exceeds the supported size')
}

fn (mut e Eval) maybe_call_runtime_native_builtin(fn_name string, args []Value) !MaybeValue {
	if fn_name == 'v3_bench_peak_rss_kb' {
		if e.comptime_mode {
			return error('vmeta: host peak memory is not available at compile time')
		}
		if args.len != 0 {
			return error('v.eval: native peak memory expects no arguments')
		}
		$if windows {
			return error('v.eval: native peak memory helper is not available on Windows')
		} $else {
			// Use the compiler's helper for its platform units and failure sentinel.
			return runtime_os_value(Value(C.v3_bench_peak_rss_kb()))
		}
	}
	if fn_name != 'v3_modulecache_file_metadata' { return MaybeValue{} }
	if e.comptime_mode {
		return error('vmeta: host file metadata is not available at compile time')
	}
	if args.len != 9 {
		return error('v.eval: native file metadata expects a path, flags, and seven output pointers')
	}
	path := e.runtime_native_cstring(args[0])!
	nofollow := int(e.value_as_int(args[1])!)
	mut outputs := []ReferenceValue{cap: 7}
	for arg in args[2..] {
		if arg !is ReferenceValue {
			return reference_error('v.eval: native file metadata expects output pointers')
		}
		if !isnil(arg.allocation) && arg.allocation.readonly {
			return reference_error('v.eval: native file metadata cannot write immutable storage')
		}
		// Validate the complete output range before invoking the native helper.
		for offset in 0 .. 8 { _ = e.reference_byte(arg, i64(offset))! }
		outputs << (e.cast_reference(arg, flat.source_type_id('&u64'))! as ReferenceValue)
	}
	mut values := [7]u64{}
	kind := C.v3_modulecache_file_metadata(&char(path.str), nofollow, &values[0], &values[1],
		&values[2], &values[3], &values[4], &values[5], &values[6])
	if kind != 0 {
		for index, reference in outputs {
			e.reference_write(reference, Value(EnumValue{ type_name: flat.source_type_u64, value: i64(values[index]) }))!
		}
	}
	return runtime_os_value(Value(i64(kind)))
}
