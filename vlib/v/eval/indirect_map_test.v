module eval

import os

fn checked_indirect_map_output(source string, suffix string) string {
	dir := os.join_path(os.vtmp_dir(), 'eval_indirect_map_${suffix}_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	file := os.join_path(dir, 'main.v')
	os.write_file(file, source) or { panic(err) }
	result := os.exec([@VEXE, '-no-parallel', '-cc', @CCOMPILER, '-gc', 'none', 'run', file])
	assert result.exit_code == 0, result.output
	return result.output
}

fn test_eval_indirect_map_assignment_inserts_entries_without_rebinding_pointers() {
	source := '
struct Table {
mut:
	values map[string]int
}
fn main() {
	unsafe {
		mut table := &Table(vcalloc(int(sizeof(Table))))
		*table = Table{values: map[string]int{}}
		identity := table
		table.values["new"] = 19
		table.values["new"] += 4
		table.values["counter"]++
		assert table == identity
		assert table.values["new"] == 23
		assert table.values["counter"] == 1
		entry := &table.values["new"]
		table.values["new"] = 31
		assert *entry == 31
		absent := &table.values["absent"]
		*absent = 99
		assert "absent" !in table.values
		mut values := map[string]int{}
		pointer := &values
		(*pointer)["direct"] = 7
		assert values["direct"] == 7
		println("indirect entries inserted")
		free(table)
	}
}
'
	expected := checked_indirect_map_output(source, 'direct')
	mut e := create()
	e.run_text(source) or { panic(err) }
	assert e.stdout() == expected
	assert expected == 'indirect entries inserted\n'
}

fn test_eval_indirect_nested_map_assignment_preserves_defaults_and_widths() {
	source := '
struct Bucket {
mut:
	small u8
	values map[string]u32
}
struct Tree {
mut:
	paths map[string]map[string]u16
	groups map[string]Bucket
}
fn main() {
	unsafe {
		mut tree := &Tree(vcalloc(int(sizeof(Tree))))
		*tree = Tree{
			paths: map[string]map[string]u16{}
			groups: map[string]Bucket{}
		}
		tree.paths["left"]["x"] = u16(0x1234)
		tree.paths["right"]["y"] = u16(0xabcd)
		assert tree.paths["left"].len == 1
		assert tree.paths["right"].len == 1
		assert tree.paths["left"]["x"] == u16(0x1234)
		assert tree.paths["right"]["y"] == u16(0xabcd)
		tree.groups["one"].small = 250
		tree.groups["one"].small += 10
		tree.groups["one"].values["a"] = u32(0x11223344)
		tree.groups["two"].values["b"] = u32(0xaabbccdd)
		assert tree.groups["one"].small == u8(4)
		assert tree.groups["two"].small == 0
		assert tree.groups["one"].values.len == 1
		assert tree.groups["two"].values.len == 1
		assert tree.groups["one"].values["a"] == u32(0x11223344)
		assert tree.groups["two"].values["b"] == u32(0xaabbccdd)
		println("nested widths preserved")
		free(tree)
	}
}
'
	expected := checked_indirect_map_output(source, 'nested')
	mut e := create()
	e.run_text(source) or { panic(err) }
	assert e.stdout() == expected
	assert expected == 'nested widths preserved\n'
}

fn test_eval_indirect_map_assignment_preserves_rhs_effects_and_single_evaluation() {
	source := '
struct Table {
mut:
	values map[string]int
	other int
}
struct Calls {
mut:
	receivers int
	keys int
	rhs int
}
fn receiver(mut calls Calls, table &Table) &Table {
	calls.receivers++
	return table
}
fn key(mut calls Calls) string {
	calls.keys++
	return "selected"
}
fn rhs(mut calls Calls, mut table Table) int {
	calls.rhs++
	table.values["side"] = 73
	table.other = 91
	return 7
}
fn replacing_rhs(mut calls Calls, mut table Table) int {
	calls.rhs++
	table.values = {"replacement": 88}
	table.other = 101
	return 9
}
fn main() {
	unsafe {
		mut table := &Table(vcalloc(int(sizeof(Table))))
		*table = Table{values: map[string]int{}}
		identity := table
		mut calls := Calls{}
		receiver(mut calls, table).values[key(mut calls)] = rhs(mut calls, mut *table)
		assert calls.receivers == 1 && calls.keys == 1 && calls.rhs == 1
		assert table.values["selected"] == 7
		assert table.values["side"] == 73
		assert table.other == 91
		table.values["selected"] += rhs(mut calls, mut *table)
		table.values["selected"]++
		assert calls.receivers == 1 && calls.keys == 1 && calls.rhs == 2
		assert table.values["selected"] == 15
		receiver(mut calls, table).values[key(mut calls)] = replacing_rhs(mut calls, mut *table)
		assert calls.receivers == 2 && calls.keys == 2 && calls.rhs == 3
		assert table == identity
		assert table.other == 101
		assert table.values == {"replacement": 88, "selected": 9}
		println("indirect effects preserved")
		free(table)
	}
}
'
	expected := checked_indirect_map_output(source, 'effects')
	mut e := create()
	e.run_text(source) or { panic(err) }
	assert e.stdout() == expected
	assert expected == 'indirect effects preserved\n'
}
