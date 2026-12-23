module fastc

import os
import time
import v.cmdexec
import v.pref

const fastc_header_probe_root = os.join_path(os.vtmp_dir(),
	'fastc_header_probe_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(fastc_header_probe_root) or {}
}

// The shared cases have separate C storage. The other three use local values.
fn fastc_header_probe_cases(target_headers bool) []string {
	common := ['pointer_array_search', 'pointer_cast_bits', 'string_append_clone']
	if target_headers {
		return common
	}
	return [...common, 'expression_dispatch', 'volatile_local', 'pre_rendered_fallback']
}

fn fastc_header_probe_program(target_headers bool) !string {
	root := os.join_path(fastc_header_probe_root, 'headers_${target_headers}')
	program := os.join_path(root, 'program')
	if os.is_executable(program) {
		return program
	}
	mut cases := {
		'pointer_array_search': fastc_header_pointer_array_search_source
		'pointer_cast_bits':    fastc_header_pointer_cast_bits_source
		'string_append_clone':  fastc_header_string_append_clone_source
	}
	// The expression probe originally used the default header mode.
	if !target_headers {
		cases['expression_dispatch'] = fastc_header_expression_dispatch_source
		cases['volatile_local'] = $embed_file('testdata/shared_hosted/volatile_local.vv').to_string()
		cases['pre_rendered_fallback'] = $embed_file('testdata/shared_hosted/pre_rendered_fallback.vv').to_string()
	}
	headers := {
		'pointer_array_search': fastc_header_pointer_array_search_header
		'pointer_cast_bits':    fastc_header_pointer_cast_bits_header
		'volatile_local':       FastcProbeHeader{
			name:   'volatile_qualifiers.h'
			source: $embed_file('testdata/shared_hosted/volatile_qualifiers.h').to_string()
		}
		'string_append_clone':  fastc_header_string_append_clone_header
	}
	mut imports := []string{cap: cases.len}
	mut branches := []string{cap: cases.len}
	for name, fixture in cases {
		probe := 'probe_${name}'
		probe_dir := os.join_path(root, probe)
		os.mkdir_all(probe_dir)!
		if header := headers[name] {
			os.write_file(os.join_path(probe_dir, header.name), header.source)!
		}
		assert fixture.starts_with('module main\n') && fixture.contains('\nfn main() {'), name
		source := fixture.replace_once('module main\n', 'module ${probe}\n').replace_once('\nfn main() {',
			'\npub fn exercise() {')
		os.write_file(os.join_path(probe_dir, '${probe}.v'), source)!
		imports << 'import ${probe}'
		branches << '"${name}" { ${probe}.exercise() }'
	}
	mut batch := '"all_probes" {\n'
	for name in fastc_header_probe_cases(target_headers) {
		batch += 'println("${name}")\nprobe_${name}.exercise()\n'
	}
	branches << batch + 'println("end")\n}'
	source := 'module main
${imports.join('\n')}

fn C.getenv(&char) &char

fn main() {
    selected := unsafe { C.getenv(c"FASTC_HEADER_PROBE") }
    if selected == unsafe { nil } { panic("missing FastC header probe") }
    match unsafe { cstring_to_vstring(selected) } {
        ${branches.join('\n')}
        else { panic("unknown FastC header probe") }
    }
}
'
	os.write_file(os.join_path(root, 'main.v'), source)!
	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	prefs.building_v = true
	prefs.backend = 'fastc'
	prefs.ccompiler = 'clang'
	prefs.user_defines = ['gc_none', 'no_backtrace', 'v3_backend']
	prefs.target_libc_headers = target_headers
	c_source := generate_files([root], prefs)!
	c_path := os.join_path(root, 'main.c')
	os.write_file(c_path, c_source)!
	mut flags := ['-std=gnu11', '-pthread', '-O2']
	if !target_headers {
		flags << '-Werror=incompatible-pointer-types'
	}
	build := cmdexec.run('cc', [...flags, '-o', program, c_path])
	assert build.exit_code == 0, 'target headers ${target_headers}: ${build.output}'
	return program
}

struct FastcProbeHeader {
	name   string
	source string
}

fn run_fastc_header_probe(name string, target_headers bool) os.Result {
	program := fastc_header_probe_program(target_headers) or { panic(err) }
	if os.getenv('VTEST_ONLY_FN') != '' {
		return cmdexec.run_in_merged_with_env(program, [], '', {
			'FASTC_HEADER_PROBE': name
		})
	}
	completed := program + '.passed'
	if os.is_file(completed) {
		return os.Result{}
	}
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		'FASTC_HEADER_PROBE': 'all_probes'
	})
	if run.exit_code == 0 {
		assert run.output.split_into_lines() == [
			...fastc_header_probe_cases(target_headers),
			'end',
		], run.output
		os.write_file(completed, '') or { panic(err) }
	}
	return run
}

const fastc_header_expression_dispatch_source = r'module main

struct Leaf { mut: value int }
struct Branch { mut: value int }
type Tree = Leaf | Branch
enum Mark { ready waiting }
type Alias = Mark

fn optional(found bool) ?int {
	if !found { return none }
	return 41
}

fn propagate(found bool) ?int {
	value := optional(found)?
	return value + 1
}

fn forward(found bool) ?int {
	return optional(found)?
}

fn set_common(mut tree Tree, value int) {
	tree.value = value
}

fn main() {
	leaf := Tree(Leaf{value: 7})
	branch := Tree(Branch{value: 5})
	assert (leaf is Leaf && (leaf as Leaf).value == 7) && !(branch is Leaf)
	assert branch !is Leaf || (branch as Leaf).value == 0
	assert (leaf as Leaf).value + (branch as Branch).value == 12
	mut total := 3
	total += (leaf as Leaf).value
	assert total == 10
	assert (propagate(true) or { 0 }) == 42
	assert (propagate(false) or { 9 }) == 9
	assert (forward(true) or { 0 }) == 41
	assert (forward(false) or { 8 }) == 8
	mut records := map[string]Leaf{}
	records["first"].value = 10
	records["first"].value++
	records["first"].value--
	assert records["first"].value == 10
	mut values := [1, 2, 3]
	values[0]++
	values[1]--
	values[2] += total
	assert values == [2, 1, 13]
	fixed := [4, 5, 6]!
	assert fixed.len + total == 13
	assert Alias.ready == Mark.ready
	mut common := Tree(Leaf{value: 2})
	set_common(mut common, total)
	assert common.value == 10
	common = Branch{value: 1}
	set_common(mut common, values[2])
	assert common.value == 13
}
'

fn test_fastc_expression_dispatch_preserves_rewritten_and_mutating_operands() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_header_probe('expression_dispatch', false)
	assert run.exit_code == 0, run.output
}

const fastc_header_pointer_array_search_header = FastcProbeHeader{
	name:   'native.h'
	source: r'#ifndef FASTC_POINTER_ARRAY_SEARCH_H
#define FASTC_POINTER_ARRAY_SEARCH_H
#include <stdint.h>
static uint64_t search_records[4][2] = {
    { UINT64_C(0x1122334455667788), 11 },
    { UINT64_C(0x2233445566778899), 22 },
    { UINT64_C(0x33445566778899aa), 33 },
    { 0, 44 }
};
static void *search_record(int index) {
    /* A pointee comparison falsely matches record 0 when record 3 is absent. */
    search_records[3][0] = (uint64_t)(uintptr_t)search_records[0];
    return search_records[index];
}
#endif
'
}

const fastc_header_pointer_array_search_source = r'module main

#include "@DIR/native.h"

struct Record {
	first_word u64
	marker u64
}

type RecordRef = &Record
type NestedRecordRef = RecordRef
type RecordRefs = []&Record

struct Holder {
mut:
	items []&Record
}

struct Counter {
mut:
	calls int
}

fn C.search_record(index int) voidptr

fn next_pointer(mut counter Counter, pointer &Record) &Record {
	counter.calls++
	return pointer
}

fn main() {
	first := unsafe { &Record(C.search_record(0)) }
	middle := unsafe { &Record(C.search_record(1)) }
	last := unsafe { &Record(C.search_record(2)) }
	missing := unsafe { &Record(C.search_record(3)) }
	assert first.marker == 11 && middle.marker == 22 && last.marker == 33
	assert missing.first_word == unsafe { u64(first) }
	mut values := [first, middle, last, middle]
	assert values.index(first) == 0, "first pointer"
	assert values.index(middle) == 1, "middle pointer"
	assert values.index(last) == 2, "last distinct pointer"
	assert values.index(missing) == -1, "missing pointer with matching pointee bytes"
	assert values.last_index(middle) == 3, "last duplicate pointer"
	assert values.last_index(first) == 0
	assert values.last_index(missing) == -1
	raw_values := [voidptr(first), voidptr(middle), voidptr(last), voidptr(middle)]
	assert raw_values.index(voidptr(middle)) == 1
	assert raw_values.last_index(voidptr(middle)) == 3
	assert raw_values.index(voidptr(missing)) == -1
	nil_pointer := unsafe { &Record(nil) }
	nil_values := [first, nil_pointer, middle, nil_pointer]
	assert nil_values.index(nil_pointer) == 1
	assert nil_values.last_index(nil_pointer) == 3
	empty := []&Record{}
	assert empty.index(first) == -1 && empty.last_index(first) == -1
	aliases := [RecordRef(first), RecordRef(middle), RecordRef(last), RecordRef(middle)]
	assert aliases.index(RecordRef(middle)) == 1
	assert aliases.last_index(RecordRef(middle)) == 3
	assert aliases.index(RecordRef(missing)) == -1
	nested_aliases := [NestedRecordRef(first), NestedRecordRef(middle)]
	assert nested_aliases.index(NestedRecordRef(middle)) == 1
	assert nested_aliases.last_index(NestedRecordRef(first)) == 0
	array_alias := RecordRefs([first, middle, last, middle])
	assert array_alias.index(middle) == 1
	assert array_alias.last_index(middle) == 3
	mut holder := Holder{items: [first, middle, last, middle]}
	assert holder.items.index(middle) == 1
	assert holder.items.last_index(middle) == 3
	holder_pointer := &holder
	assert holder_pointer.items.index(last) == 2
	array_pointer := &values
	assert array_pointer.index(middle) == 1
	assert array_pointer.last_index(middle) == 3
	member_pointer := &holder.items
	assert member_pointer.index(last) == 2
	mut calls := Counter{}
	assert values.index(next_pointer(mut calls, middle)) == 1
	assert calls.calls == 1, "index argument evaluated once"
	assert values.last_index(next_pointer(mut calls, middle)) == 3
	assert calls.calls == 2, "last_index argument evaluated once"
	mut removed := [first, middle, last]
	removed.delete(removed.index(middle))
	assert removed.len == 2 && removed[0] == first && removed[1] == last
}
'

fn test_fastc_pointer_array_searches_compare_pointer_values() {
	$if !macos && !linux {
		return
	}
	for target_headers in [false, true] {
		run := run_fastc_header_probe('pointer_array_search', target_headers)
		assert run.exit_code == 0, 'target headers ${target_headers}: ${run.output}'
	}
}

const fastc_header_pointer_cast_bits_header = FastcProbeHeader{
	name:   'native.h'
	source: r'#include <stdint.h>
static inline void *sentinel_pointer(void) { return (void *)(uintptr_t)0x4015c000; }
static inline uint64_t pointer_bits(void *pointer) { return (uint64_t)(uintptr_t)pointer; }
'
}

const fastc_header_pointer_cast_bits_source = r'module main
import strings
#include "@DIR/native.h"
type Address = u64
type WordRef = &u64
type BlockRef = &Block
type Opaque = voidptr
struct Block { value u64 }
struct Holder { pointer &u64 }
fn C.sentinel_pointer() voidptr
fn C.pointer_bits(pointer voidptr) u64
fn pointer_integer(pointer &u64) u64 { return unsafe { u64(pointer) } }
fn pointer_size(pointer &u64) uint { return unsafe { uint(pointer) } }
fn pointer_alias_integer(pointer WordRef) Address { return unsafe { Address(pointer) } }
fn pointer_alias_opaque(pointer WordRef) Opaque { return unsafe { Opaque(pointer) } }
fn native_alias_pointer() BlockRef { return unsafe { BlockRef(C.sentinel_pointer()) } }
fn returned_pointer() &u64 { return unsafe { &u64(C.sentinel_pointer()) } }
fn borrowed_scalar[T](mut value T) u64 { return unsafe { u64(value) } }
fn borrowed_size[T](mut value T) uint { return unsafe { uint(value) } }
fn borrowed_opaque[T](mut value T) voidptr { return unsafe { voidptr(value) } }
fn borrowed_scalar_pointer[T](mut value T) &u8 { return unsafe { &u8(value) } }
fn borrowed_scalar_value[T](mut value T) u64 { return unsafe { u64(*value) } }
fn borrowed_pointer(mut pointer WordRef) u64 { return unsafe { u64(pointer) } }
fn borrowed_aggregate(mut value Block) u64 { return unsafe { u64(value) } }
fn borrowed_array(mut value []u8) &[]u8 { return unsafe { &[]u8(value) } }
fn borrowed_array_opaque(mut value []u8) voidptr { return unsafe { voidptr(value) } }
fn borrowed_builder(mut value strings.Builder) &[]u8 { return unsafe { &[]u8(value) } }
fn borrowed_map(mut value map[u64]u64) voidptr { return unsafe { voidptr(value) } }
fn borrowed_map_integer(mut value map[u64]u64) u64 { return unsafe { u64(value) } }
fn main() {
	pointer := returned_pointer()
	expected := C.pointer_bits(C.sentinel_pointer())
	assert pointer_integer(pointer) == expected
	assert pointer_size(pointer) == uint(expected)
	assert pointer_alias_integer(WordRef(pointer)) == Address(expected)
	assert C.pointer_bits(pointer_alias_opaque(WordRef(pointer))) == expected
	assert C.pointer_bits(native_alias_pointer()) == expected
	mut pointer_alias := WordRef(pointer)
	assert borrowed_pointer(mut pointer_alias) == C.pointer_bits(voidptr(&pointer_alias))
	holder := Holder{pointer: pointer}
	assert unsafe { u64(holder.pointer) } == expected
	assert unsafe { u64(returned_pointer()) } == expected
	mut value := u64(73)
	value_address := C.pointer_bits(voidptr(&value))
	assert borrowed_scalar(mut value) == value_address
	assert borrowed_size(mut value) == uint(value_address)
	assert C.pointer_bits(borrowed_opaque(mut value)) == value_address
	assert C.pointer_bits(borrowed_scalar_pointer(mut value)) == value_address
	assert borrowed_scalar_value(mut value) == 73
	mut block := Block{value: 91}
	assert borrowed_aggregate(mut block) == C.pointer_bits(voidptr(&block))
	mut values := [u8(1), 2]
	array_address := C.pointer_bits(voidptr(&values))
	assert C.pointer_bits(borrowed_array(mut values)) == array_address
	assert C.pointer_bits(borrowed_array_opaque(mut values)) == array_address
	mut builder := strings.new_builder(8)
	assert C.pointer_bits(borrowed_builder(mut builder)) == C.pointer_bits(voidptr(&builder))
	unsafe { builder.free() }
	mut mapped := map[u64]u64{}
	map_address := C.pointer_bits(voidptr(&mapped))
	assert C.pointer_bits(borrowed_map(mut mapped)) == map_address
	assert borrowed_map_integer(mut mapped) == map_address
}
'

fn test_fastc_explicit_pointer_casts_preserve_address_bits() {
	$if !macos && !linux {
		return
	}
	for target_headers in [false, true] {
		run := run_fastc_header_probe('pointer_cast_bits', target_headers)
		assert run.exit_code == 0, 'target headers ${target_headers}: ${run.output}'
	}
}

const fastc_header_string_append_clone_header = FastcProbeHeader{
	name:   'optional.h'
	source: r'static unsigned char optional_bytes[] = "optional";
static unsigned char *optional_storage(void) { return optional_bytes; }
'
}

const fastc_header_string_append_clone_source = r'module main
#include "@DIR/optional.h"
type Text = string
struct Holder {
mut:
	text string
	items []string
}
struct Counter {
mut:
	value int
}
fn mutate_original(value string) {
	// Keep the allocation alive and change its bytes to detect descriptor sharing.
	unsafe { value.str[0] = `X` }
}
fn returned(mut calls Counter) string {
	calls.value++
	return "returned".clone()
}
fn C.optional_storage() &u8
fn optional() ?string { return unsafe { tos(C.optional_storage(), 8) } }
fn buffer(value string) voidptr { return unsafe { value.str } }
fn main() {
	local := "local".clone()
	mut values := []string{}
	values << local
	mutate_original(local)
	assert local == "Xocal"
	assert values[0] == "Xocal", "local string append"
	mut holder := Holder{text: "field".clone()}
	values << holder.text
	mutate_original(holder.text)
	assert values[1] == "Xield", "field string append"
	mut source := ["index".clone()]
	values << source[0]
	mutate_original(source[0])
	assert values[2] == "Xndex", "indexed string append"
	mut slice_source := ["sliced".clone()]
	mut slice_values := []string{}
	slice_values << slice_source[..][0]
	mutate_original(slice_source[0])
	assert slice_values[0] == "Xliced", "slice-indexed string append"
	member := "member".clone()
	holder.items << member
	mutate_original(member)
	assert holder.items[0] == "Xember", "member array target"
	map_value := "mapped".clone()
	mut mapped := map[string][]string{}
	mapped["out"] = []string{}
	mapped["out"] << map_value
	mutate_original(map_value)
	assert mapped["out"][0] == "Xapped", "map array target"
	nested_value := "nested".clone()
	mut nested := [][]string{len: 1}
	nested[0] << nested_value
	mutate_original(nested_value)
	assert nested[0][0] == "Xested", "nested array target"
	mut incoming := ["bulk".clone()]
	mut bulk := []string{}
	bulk << incoming
	mutate_original(incoming[0])
	// Single and bulk append both copy string descriptors.
	assert bulk[0] == "Xulk", "bulk append keeps descriptor sharing"
	alias_value := Text("alias".clone())
	mut aliases := []Text{}
	aliases << alias_value
	mutate_original(alias_value)
	assert aliases[0] == Text("Xlias"), "string alias append"
	clone_value := "cloned".clone()
	mut copies := []string{}
	copies << clone_value.clone()
	mutate_original(clone_value)
	assert copies[0] == "cloned", "explicit clone keeps independent bytes"
	mut calls := Counter{}
	values << returned(mut calls)
	values << "literal"
	assert calls.value == 1 && values[3] == "returned" && values[4] == "literal"
	mut optional_values := []string{}
	optional_values << (optional() or { panic("missing optional string") })
	assert optional_values[0] == "optional"
	assert buffer(optional_values[0]) == voidptr(C.optional_storage()), "optional call transfers its buffer"
}
'

fn test_fastc_string_appends_share_storage_and_preserve_bulk_semantics() {
	$if !macos && !linux {
		return
	}
	for target_headers in [false, true] {
		run := run_fastc_header_probe('string_append_clone', target_headers)
		assert run.exit_code == 0, 'target headers ${target_headers}: ${run.output}'
	}
}

fn test_fastc_volatile_locals_preserve_scalar_and_mmio_pointer_qualifiers() {
	$if macos || linux {
		run := run_fastc_header_probe('volatile_local', false)
		assert run.exit_code == 0, run.output
	}
}

fn test_fastc_pre_rendered_fallbacks_borrow_values_with_stable_storage() {
	$if macos || linux {
		run := run_fastc_header_probe('pre_rendered_fallback', false)
		assert run.exit_code == 0, run.output
	}
}
