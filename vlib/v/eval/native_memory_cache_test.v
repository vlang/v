module eval

import os
import v.flat

fn test_eval_native_fixed_string_array_updates_retain_bounded_views() {
	source := '
struct TextCache {
mut:
	values [32]string
}
fn put_text(mut values [32]string, slot int, text string) {
	values[slot] = text
}
fn main() {
	unsafe {
		mut cache := &TextCache(vcalloc(int(sizeof(TextCache))))
		put_text(mut cache.values, 0, "anchor")
		alias := &cache.values[0]
		for i in 0 .. 64 {
			text := if i % 2 == 0 { "alpha" } else { "omega" }
			put_text(mut cache.values, 31, text)
			assert *alias == "anchor"
			assert cache.values[15] == ""
			assert cache.values[31] == text
		}
		// Independent header writes must invalidate cached strings and their arrays.
		length := &int(&u8(alias) + sizeof(voidptr))
		*length = 2
		assert cache.values[0] == "an"
		(&u8(alias))[sizeof(voidptr)] = 1
		assert *alias == "a"
		assert cache.values[31] == "omega"
		put_text(mut cache.values, 0, "restored")
		assert *alias == "restored"
		assert cache.values[15] == ""
		println("fixed string cache and overlaps passed")
		free(cache)
	}
}
'
	dir := os.join_path(os.vtmp_dir(), 'eval_native_string_cache_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	os.write_file(path, source) or { panic(err) }
	compiled := os.exec([@VEXE, '-no-parallel', '-no-prealloc', '-cc', @CCOMPILER, '-gc', 'none',
		'run', path])
	assert compiled.exit_code == 0, compiled.output
	mut e := create()
	e.run_text(source) or { panic(err.msg() + '\n' + e.stdout()) }
	assert e.stdout() == compiled.output
	assert e.stdout() == 'fixed string cache and overlaps passed\n'
	mut borrowed_views := 0
	for allocation in e.memory.allocations { borrowed_views += allocation.string_views.len }
	// Repeated typed updates must not deserialize the entire native array and
	// retain a fresh borrowed string view for every untouched slot on each call.
	assert borrowed_views <= 16, 'retained ${borrowed_views} borrowed views after bounded updates'
	assert e.memory.strings.len <= 32, 'retained ${e.memory.strings.len} string identities after bounded updates'
}

fn test_eval_nil_empty_string_reads_do_not_create_cached_views() {
	mut e := create()
	pointer := ReferenceValue{ type_name: flat.source_type_byteptr }
	initial := e.memory.strings.len
	for _ in 0 .. 128 {
		value := e.reference_string(pointer, 0) or { panic(err) }
		assert value.len == 0
		assert is_nil_reference(e.string_reference(value))
	}
	assert e.memory.strings.len == initial
	assert e.memory.allocations.len == 0
	assert e.memory.managed_strings.len == 0
}
