module eval

import os
import v.flat

fn test_eval_native_peak_memory_matches_host_observation() {
	$if !windows {
		mut e := create()
		before := C.v3_bench_peak_rss_kb()
		result := e.maybe_call_runtime_native_builtin('v3_bench_peak_rss_kb', []) or { panic(err) }
		after := C.v3_bench_peak_rss_kb()
		assert result.found
		assert result.value is i64
		actual := e.value_as_int(result.value) or { panic(err) }
		if before < 0 || after < 0 {
			assert actual == -1
		} else {
			// The evaluator may increase this process's peak between observations.
			assert actual >= before
			assert actual <= after
		}
		e.run_text('fn C.v3_bench_peak_rss_kb() i64
fn main() {
	peak := C.v3_bench_peak_rss_kb()
	assert sizeof(peak) == 8
	assert peak == -1 || peak > 0
	println(peak)
}
') or { panic(err) }
		observed := e.stdout().trim_space().i64()
		latest := C.v3_bench_peak_rss_kb()
		if observed >= 0 && after >= 0 && latest >= 0 {
			assert observed >= after
			assert observed <= latest
		} else {
			assert observed == -1
		}
	}
}

fn test_eval_native_peak_memory_rejects_arguments_and_comptime() {
	mut e := create()
	mut rejected := false
	e.maybe_call_runtime_native_builtin('v3_bench_peak_rss_kb', [Value(i64(1))]) or {
		assert err.msg().contains('expects no arguments')
		rejected = true
	}
	assert rejected
	e.comptime_mode = true
	e.maybe_call_runtime_native_builtin('v3_bench_peak_rss_kb', []) or {
		assert err.msg() == 'vmeta: host peak memory is not available at compile time'
		return
	}
	assert false
}

fn native_metadata_expected(path string, nofollow int) string {
	mut values := [7]u64{}
	kind := C.v3_modulecache_file_metadata(&char(path.str), nofollow, &values[0], &values[1],
		&values[2], &values[3], &values[4], &values[5], &values[6])
	mut lines := [kind.str()]
	for value in values { lines << value.str() }
	return lines.join('\n') + '\n'
}

fn evaluate_native_metadata(path string, nofollow int) !string {
	mut e := create()
	e.set_script_args(['probe', path, nofollow.str()])
	e.run_text('import os
fn C.v3_modulecache_file_metadata(&char, int, &u64, &u64, &u64, &u64, &u64, &u64, &u64) int
struct Metadata {
mut:
	device u64
	inode u64
	size u64
	mtime_seconds u64
	mtime_nanoseconds u64
	ctime_seconds u64
	ctime_nanoseconds u64
}
fn main() {
	mut metadata := Metadata{}
	kind := C.v3_modulecache_file_metadata(&char(os.args[1].str), os.args[2].int(),
		&metadata.device, &metadata.inode, &metadata.size, &metadata.mtime_seconds,
		&metadata.mtime_nanoseconds, &metadata.ctime_seconds, &metadata.ctime_nanoseconds)
	println(kind)
	println(metadata.device)
	println(metadata.inode)
	println(metadata.size)
	println(metadata.mtime_seconds)
	println(metadata.mtime_nanoseconds)
	println(metadata.ctime_seconds)
	println(metadata.ctime_nanoseconds)
}
')!
	return e.stdout()
}

fn test_eval_native_file_metadata_matches_host_outputs() {
	path := os.join_path(os.vtmp_dir(), 'eval_native_metadata_${os.getpid()}.txt')
	os.write_file(path, 'precise metadata\n') or { panic(err) }
	defer { os.rm(path) or {} }
	for nofollow in [0, 1] {
		actual := evaluate_native_metadata(path, nofollow) or { panic(err) }
		assert actual == native_metadata_expected(path, nofollow)
	}
	missing := path + '.missing'
	assert evaluate_native_metadata(missing, 0) or { panic(err) } == native_metadata_expected(missing, 0)
}

fn test_eval_native_file_metadata_preserves_symlink_kind() {
	$if windows {
		return
	}
	path := os.join_path(os.vtmp_dir(), 'eval_native_metadata_link_${os.getpid()}.txt')
	link := path + '.link'
	os.write_file(path, 'linked') or { panic(err) }
	os.symlink(path, link) or { panic(err) }
	defer {
		os.rm(link) or {}
		os.rm(path) or {}
	}
	for nofollow in [0, 1] {
		assert evaluate_native_metadata(link, nofollow) or { panic(err) } == native_metadata_expected(link, nofollow)
	}
}

fn test_eval_native_file_metadata_failure_keeps_output_storage() {
	mut e := create()
	path := os.join_path(os.vtmp_dir(), 'eval_native_metadata_absent_${os.getpid()}')
	os.rm(path) or {}
	mut args := [Value(e.string_reference(path)), Value(i64(0))]
	mut outputs := []ReferenceValue{}
	for _ in 0 .. 7 {
		reference := ReferenceValue{
			type_name: flat.source_type_id('&u64')
			cell:      &ReferenceCell{ value: Value(EnumValue{ type_name: flat.source_type_u64, value: 77 }) }
		}
		args << Value(reference)
		outputs << reference
	}
	result := e.maybe_call_runtime_native_builtin('v3_modulecache_file_metadata', args) or { panic(err) }
	assert result.found
	assert e.value_as_int(result.value) or { -1 } == 0
	for reference in outputs {
		assert e.value_as_int(e.reference_read(reference) or { panic(err) }) or { -1 } == 77
	}
}

fn test_eval_native_file_metadata_rejects_unbounded_input_and_small_outputs() {
	mut e := create()
	buffer := e.memory_allocate(2) or { panic(err) }
	e.native_write_bytes(Value(buffer), [u8(65), 66]) or { panic(err) }
	mut rejected := false
	e.runtime_native_cstring(Value(buffer)) or { rejected = true }
	assert rejected
	mut args := [Value(e.string_reference(@FILE)), Value(i64(0))]
	for _ in 0 .. 7 { args << Value(e.memory_allocate(1) or { panic(err) }) }
	rejected = false
	e.maybe_call_runtime_native_builtin('v3_modulecache_file_metadata', args) or { rejected = true }
	assert rejected
	e.comptime_mode = true
	e.maybe_call_runtime_native_builtin('v3_modulecache_file_metadata', args) or {
		assert err.msg().contains('not available at compile time')
		return
	}
	assert false
}
