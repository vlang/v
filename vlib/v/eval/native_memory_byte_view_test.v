module eval

import os

fn test_eval_managed_byte_offsets_append_structs_within_array_capacity() {
	source := '
enum NodeKind as u8 { empty token branch }
struct Node {
	value u32
	kind NodeKind
	text string
}
struct Arena {
mut:
	nodes []Node
}
fn (mut arena Arena) add(node Node) int {
	id := arena.nodes.len
	if arena.nodes.len < arena.nodes.cap {
		unsafe {
			mut slot := &Node(&u8(arena.nodes.data) + uint(arena.nodes.len) * sizeof(Node))
			*slot = node
			arena.nodes.len++
		}
		return id
	}
	arena.nodes << node
	return id
}
fn main() {
	mut arena := Arena{nodes: []Node{cap: 4}}
	assert arena.add(Node{value: 7, kind: .token, text: "first"}) == 0
	assert arena.add(Node{value: 13, kind: .branch, text: "second"}) == 1
	assert arena.nodes.len == 2
	assert arena.nodes[0].value == 7
	assert arena.nodes[0].kind == .token
	assert arena.nodes[1].text == "second"
	unsafe {
		base := &u8(arena.nodes.data)
		slot := &Node(base + sizeof(Node))
		assert slot == &arena.nodes[1]
		assert slot.value == 13
		assert slot.kind == .branch
		assert (base + sizeof(Node)) - base == sizeof(Node)
		assert (&Node(base + uint(arena.nodes.cap) * sizeof(Node))) - &arena.nodes[0] == arena.nodes.cap
		interior := base + 1
		address := u64(voidptr(interior))
		alias := &u8(voidptr(address))
		assert alias == interior
		assert alias != base
		assert alias - base == 1
		assert (base + sizeof(Node) - sizeof(Node)) == base
	}
	println("managed append passed")
}
'
	dir := os.join_path(os.vtmp_dir(), 'eval_managed_byte_view_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	file := os.join_path(dir, 'main.v')
	os.write_file(file, source) or { panic(err) }
	compiled := os.exec([@VEXE, '-no-parallel', '-cc', @CCOMPILER, '-gc', 'none', 'run', file])
	assert compiled.exit_code == 0, compiled.output
	mut e := create()
	e.run_text(source) or { panic(err.msg() + '\n' + e.stdout()) }
	assert e.stdout() == compiled.output
	assert e.stdout() == 'managed append passed\n'
}

fn test_eval_managed_byte_views_preserve_partial_struct_and_enum_writes() {
	mut e := create()
	e.run_text('
struct Words {
mut:
	first u32
	second u32
}
enum Code as u16 { zero one = 0x1234 two = 0x5678 }
fn main() {
	mut values := [Words{first: 0x11223344, second: 0x55667788}, Words{first: 0x99aabbcc}]
	mut destination := Words{first: 0x01020304, second: 0xaabbccdd}
	mut codes := [Code.one, Code.two]
	unsafe {
		bytes := &u8(values.data)
		assert bytes[0] == u8(0x44)
		assert bytes[1] == u8(0x33)
		bytes[1] = u8(0x42)
		assert values[0].first == u32(0x11224244)
		assert values[0].second == u32(0x55667788)
		vmemcpy(bytes + 4, bytes, 4)
		assert values[0].second == values[0].first
		vmemcpy(&u8(&destination) + 1, bytes + 1, 2)
		assert destination.first == u32(0x01224204)
		assert destination.second == u32(0xaabbccdd)
		vmemmove(bytes + 1, bytes, 3)
		assert values[0].first == u32(0x22424444)
		assert values[1].first == u32(0x99aabbcc)
		code_bytes := &u8(codes.data)
		assert code_bytes[0] == u8(0x34)
		assert code_bytes[3] == u8(0x56)
		vmemcpy(code_bytes, code_bytes + sizeof(Code), int(sizeof(Code)))
		assert codes[0] == .two
		assert codes[1] == .two
	}
}
') or { panic(err) }
}

fn test_eval_managed_byte_views_reject_access_outside_backing_storage() {
	for source in [
		'fn main() { mut values := []u32{len: 1, cap: 2}; unsafe { bytes := &u8(values.data); println(bytes[uint(values.cap) * sizeof(u32)]) } }',
		'fn main() { mut values := [u32(1)]; unsafe { bytes := &u8(values.data); println(bytes - 1) } }',
		'struct Word { value u32 } fn main() { value := Word{value: 1}; unsafe { bytes := &u8(&value); bytes[sizeof(Word)] = 2 } }',
	] {
		mut e := create()
		e.run_text(source) or {
			assert err.msg().contains('out of bounds'), err.msg()
			continue
		}
		assert false, 'managed byte view escaped its bounded storage'
	}
}

fn test_eval_allocated_field_byte_casts_keep_the_exposed_type() {
	source := '
struct Record {
mut:
	first u32
	second u32
	marks [2]u16
}
fn main() {
	unsafe {
		mut record := &Record(vcalloc(int(sizeof(Record))))
		record.first = 0x11223344
		record.second = 0xaabbccdd
		record.marks[1] = 0x5678
		bytes := &u8(&record.first)
		assert bytes[0] == u8(0x44)
		bytes[1] = u8(0x55)
		assert record.first == u32(0x11225544)
		assert record.second == u32(0xaabbccdd)
		assert (bytes + 1) - bytes == 1
		assert &u8(voidptr(u64(voidptr(bytes + 1)))) == bytes + 1
		mark := &u8(&record.marks[1])
		assert mark[0] == u8(0x78)
		mark[1] = u8(0x12)
		assert record.marks[1] == u16(0x1278)
		assert record.marks[0] == 0
		free(record)
	}
}
'
	dir := os.join_path(os.vtmp_dir(), 'eval_allocated_field_byte_view_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	file := os.join_path(dir, 'main.v')
	os.write_file(file, source) or { panic(err) }
	compiled := os.exec([@VEXE, '-no-parallel', '-cc', @CCOMPILER, '-gc', 'none', 'run', file])
	assert compiled.exit_code == 0, compiled.output
	mut e := create()
	e.run_text(source) or { panic(err.msg() + '\n' + e.stdout()) }
	assert e.stdout() == compiled.output
}
