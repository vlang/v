module eval

import os
import v.flat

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
