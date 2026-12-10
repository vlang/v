module eval

import os

fn checked_native_lvalue_output(source string, suffix string) string {
	dir := os.join_path(os.vtmp_dir(), 'eval_native_lvalue_${suffix}_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	file := os.join_path(dir, 'main.v')
	os.write_file(file, source) or { panic(err) }
	result := os.exec([@VEXE, '-no-parallel', '-cc', @CCOMPILER, '-gc', 'none', 'run', file])
	assert result.exit_code == 0, result.output
	return result.output
}

fn test_eval_native_mut_field_writes_preserve_large_fixed_array_fields() {
	source := '
struct Large {
mut:
	padding [512]u64
	count u32
}
fn increment(mut value Large) {
	value.count++
}
fn main() {
	unsafe {
		mut pointer := &Large(vcalloc(int(sizeof(Large))))
		pointer.padding[511] = 99
		increment(mut *pointer)
		assert pointer.count == 1
		assert pointer.padding[0] == 0
		assert pointer.padding[511] == 99
		println(pointer.count)
		free(pointer)
	}
}
'
	expected := checked_native_lvalue_output(source, 'large')
	mut e := create()
	e.run_text(source) or { panic(err) }
	assert e.stdout() == expected
	assert expected == '1\n'
}

fn test_eval_native_mut_fixed_string_array_updates_only_the_selected_slot() {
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
		put_text(mut cache.values, 0, "alpha")
		put_text(mut cache.values, 31, "omega")
		first := &cache.values[0]
		put_text(mut cache.values, 0, "beta")
		assert *first == "beta"
		assert cache.values[1] == ""
		assert cache.values[31] == "omega"
		println(cache.values[0] + "|" + cache.values[31])
		free(cache)
	}
}
'
	expected := checked_native_lvalue_output(source, 'strings')
	mut e := create()
	e.run_text(source) or { panic(err) }
	assert e.stdout() == expected
	assert expected == 'beta|omega\n'
}

fn test_eval_native_mut_paths_preserve_aliases_and_evaluate_indices_once() {
	source := '
struct Record {
mut:
	count u32
	other u32
	values [4]u16
}
fn selected_index(mut calls []int) int {
	calls[0]++
	return 2
}
fn changed_value(mut record Record) u16 {
	record.other = 73
	return 11
}
fn update(mut record Record, alias &Record, mut calls []int) {
	record.count++
	record.values[selected_index(mut calls)] = changed_value(mut record)
	assert alias.count == 1
	assert alias.other == 73
	assert alias.values[2] == 11
}
fn (mut record Record) update_fields() {
	record.count += 4
	record.values[1] = 9
}
fn replace(mut record Record) {
	record = Record{count: 20, other: 30, values: [u16(1), 2, 3, 4]!}
}
fn main() {
	unsafe {
		mut pointer := &Record(vcalloc(int(sizeof(Record))))
		alias := pointer
		other := &pointer.other
		mut calls := [0]
		update(mut *pointer, alias, mut calls)
		assert calls[0] == 1
		assert *other == 73
		pointer.update_fields()
		assert alias.count == 5
		assert alias.values[1] == 9
		assert alias.values[2] == 11
		replace(mut *pointer)
		assert alias.count == 20
		assert *other == 30
		assert alias.values == [u16(1), 2, 3, 4]!
		println("native aliases and replacement passed")
		free(pointer)
	}
}
'
	expected := checked_native_lvalue_output(source, 'aliases')
	mut e := create()
	e.run_text(source) or { panic(err) }
	assert e.stdout() == expected
	assert expected == 'native aliases and replacement passed\n'
}

fn test_eval_native_mut_nested_maps_attach_missing_entries() {
	source := '
struct Table {
mut:
	values map[string]map[string]int
}
fn populate(mut table Table) {
	table.values["outer"]["inner"] = 19
	assert table.values["outer"]["inner"] == 19
}
fn main() {
	unsafe {
		mut pointer := &Table(vcalloc(int(sizeof(Table))))
		*pointer = Table{values: map[string]map[string]int{}}
		populate(mut *pointer)
		assert pointer.values["outer"]["inner"] == 19
		println("nested map attached")
		free(pointer)
	}
}
'
	expected := checked_native_lvalue_output(source, 'maps')
	mut e := create()
	e.run_text(source) or { panic(err) }
	assert e.stdout() == expected
	assert expected == 'nested map attached\n'
}

fn test_eval_native_mut_dynamic_array_elements_keep_declared_widths() {
	source := '
struct Buffers {
mut:
	bytes []u8
	words []u32
}
fn first_index(mut calls []int) int {
	calls[0]++
	return 0
}
fn write_buffers(mut buffers Buffers, mut calls []int) {
	buffers.bytes[first_index(mut calls)] = 0xaa
	buffers.bytes[2] = 0xce
	buffers.words[0] = 0x11223344
	buffers.words[2] = 0xaabbccde
	unsafe {
		buffers.bytes.len = 2
		assert buffers.bytes.len == 2
		buffers.bytes.len = 3
	}
}
fn main() {
	unsafe {
		mut bytes := []u8{}
		bytes.data = vcalloc(3)
		bytes.cap = 3
		bytes.len = 3
		bytes[1] = 0xbb
		mut words := []u32{}
		words.data = vcalloc(12)
		words.cap = 3
		words.len = 3
		words[1] = 0x55667788
		mut pointer := &Buffers(vcalloc(int(sizeof(Buffers))))
		*pointer = Buffers{bytes: bytes, words: words}
		mut calls := [0]
		write_buffers(mut *pointer, mut calls)
		assert calls[0] == 1
		assert pointer.bytes.len == 3
		pointer.bytes[2] = 0xcc
		pointer.words[2] = 0xaabbccdd
		assert bytes == [u8(0xaa), 0xbb, 0xcc]
		assert words == [u32(0x11223344), 0x55667788, 0xaabbccdd]
		assert (&u8(bytes.data))[1] == 0xbb
		assert (&u32(words.data))[1] == 0x55667788
		println("native array widths passed")
		free(bytes.data)
		free(words.data)
		free(pointer)
	}
}
'
	expected := checked_native_lvalue_output(source, 'widths')
	mut e := create()
	e.run_text(source) or { panic(err) }
	assert e.stdout() == expected
	assert expected == 'native array widths passed\n'
}
