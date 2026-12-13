module eval

import os
import v.flat

fn test_eval_map_reserve_preserves_native_contents_aliases_and_effects() ! {
	source := '
struct ReserveStore {
mut:
	values map[string]u32
}
struct ReserveCalls {
mut:
	receivers int
	arguments int
}
fn reserve_values(mut values map[string]u32, count u32) {
	values.reserve(count)
}
fn reserve_receiver(mut calls ReserveCalls, store &ReserveStore) &ReserveStore {
	calls.receivers++
	return store
}
fn reserve_count(mut calls ReserveCalls, mut values map[string]u32) u32 {
	calls.arguments++
	values["argument"] = 31
	return 64
}
fn main() {
	mut values := {"first": u32(7), "second": u32(11)}
	pointer := &values
	reserve_values(mut values, 128)
	assert values.keys() == ["first", "second"]
	unsafe {
		(*pointer).reserve(0)
		(*pointer)["third"] = 19
	}
	assert values == {"first": u32(7), "second": u32(11), "third": u32(19)}
	mut clone := values.clone()
	values.delete("first")
	values.reserve(256)
	assert values.keys() == ["second", "third"]
	clone["second"] = 5
	assert values["second"] == 11
	mut store := ReserveStore{values: {"kept": u32(23)}}
	store_alias := &store
	mut calls := ReserveCalls{}
	reserve_receiver(mut calls, &store).values.reserve(reserve_count(mut calls, mut store.values))
	assert calls.receivers == 1 && calls.arguments == 1
	assert store.values == {"kept": u32(23), "argument": u32(31)}
	assert store_alias.values == store.values
	// This unsigned expression wraps to zero before the capacity hint is applied.
	store.values.reserve(u32(0xffffffff) + 1)
	assert store.values.len == 2
	mut empty := map[string]u32{}
	empty.reserve(0)
	empty.reserve(4096)
	assert empty.len == 0
	assert empty.keys().len == 0 && empty.values().len == 0
	empty["new"] = 37
	empty.delete("new")
	empty.reserve(8192)
	assert empty.len == 0
	empty["again"] = 41
	empty.clear()
	empty.reserve(8)
	empty["after clear"] = 43
	mut moved := empty.move()
	empty.reserve(16)
	empty["source"] = 47
	moved.reserve(32)
	assert empty == {"source": u32(47)}
	assert moved == {"after clear": u32(43)}
	println("map reserve preserved contents and effects")
}
'
	dir := os.join_path(os.vtmp_dir(), 'eval_map_reserve_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	os.write_file(path, source)!
	compiled := os.exec([@VEXE, '-no-parallel', '-no-prealloc', '-cc', @CCOMPILER, '-gc', 'none',
		'run', path])
	assert compiled.exit_code == 0, compiled.output
	mut e := create()
	e.run_text(source)!
	assert e.stdout() == compiled.output
	assert e.stdout() == 'map reserve preserved contents and effects\n'
}

fn test_eval_map_reserve_large_hints_do_not_materialize_spare_entries() ! {
	mut e := create()
	e.run_text('
fn reserved_values() map[int]u8 {
	mut values := {1: u8(9)}
	values.reserve(4_000_000_000)
	values.reserve(0)
	values[2] = 17
	assert values == {1: u8(9), 2: u8(17)}
	return values
}
fn main() {}
')!
	values := e.call_function('main', 'reserved_values', []Value{})!.values[0] as MapValue
	storage := values.map_storage()
	assert storage.entries.len == 2
	assert storage.entries.cap < 16
	assert storage.index.len == 2
	assert e.memory.allocations.len == 0
}

fn test_eval_map_reserve_uses_native_integer_bounds_and_remains_runtime_only() ! {
	mut e := create()
	values := e.zero_value_for_type_name(flat.source_type_id('map[int]u8'))! as MapValue
	// Exercise the native 32-bit limit without requesting a large host allocation.
	e.sizeof_type_bindings[flat.source_type_int] = TypeLayout{ size: 4, align: 4 }
	e.call_map_method(values, 'reserve', [Value(i64(0x7fffffff))])!
	mut rejected := false
	e.call_map_method(values, 'reserve', [Value(i64(0x80000000))]) or {
		assert err.msg() == 'map.reserve: max_int will be exceeded'
		rejected = true
	}
	assert rejected
	e.sizeof_type_bindings[flat.source_type_int] = TypeLayout{ size: 8, align: 8 }
	result := e.call_value_method(values, flat.source_type_id('map[int]u8'), 'reserve',
		[Value(i64(0xffffffff))])!
	assert result.value is VoidValue
	assert !result.receiver_changed
	assert result.receiver is MapValue
	assert voidptr((result.receiver as MapValue).storage) == voidptr(values.storage)
	assert values.map_storage().entries.len == 0
	assert values.map_storage().entries.cap == 0
	e.comptime_mode = true
	mut comptime_rejected := false
	e.call_map_method(values, 'reserve', [Value(i64(1))]) or {
		assert err.msg() == 'v.eval: unsupported map method `reserve`'
		comptime_rejected = true
	}
	assert comptime_rejected
}
