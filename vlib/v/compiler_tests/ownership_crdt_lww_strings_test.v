import os

fn test_ownership_crdt_lww_writer_strings() {
	root := os.join_path(os.vtmp_dir(), 'ownership_crdt_lww_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'module main

import datatypes.crdt

fn main() {
	mut m := crdt.new_lwwmap[string, string]()
	m.set("a", "A".to_owned())
	assert m.len() == 1
	assert m.get("a") or { "" } == "A"
	m.set_with_timestamp("b", "B".to_owned(), 20)
	assert m.contains("b")
	m.remove("a")
	assert !m.contains("a")
	assert m.len() == 1

	mut other := crdt.new_lwwmap[string, string]()
	other.set_with_timestamp("b", "NEW".to_owned(), 30)
	other.set_with_timestamp("c", "C".to_owned(), 30)
	m.merge(other)
	assert m.len() == 2
	assert m.get("b") or { "" } == "NEW"
	assert m.get("c") or { "" } == "C"
	assert other.get("c") or { "" } == "C"
	assert m.keys().len == 2
	assert m.values().len == 2

	mut tomb := crdt.new_lwwmap[string, string]()
	tomb.set_with_timestamp("gone", "G".to_owned(), 10)
	tomb.remove_with_timestamp("gone", 20)
	assert tomb.len() == 0
	m.merge(tomb)
	assert m.len() == 2
	assert !m.contains("gone")

	mut with_id := crdt.new_lwwmap_with_id[string, int]("id".to_owned())
	with_id.set("k", 1)
	assert with_id.id() == "id"
	assert with_id.len() == 1

	mut r := crdt.new_lwwregister[string]()
	r.set_with_timestamp("one".to_owned(), 10)
	assert r.get() or { "" } == "one"
	r.set_with_timestamp("two".to_owned(), 20)
	assert r.get() or { "" } == "two"
	mut newer := crdt.new_lwwregister[string]()
	newer.set_with_timestamp("three".to_owned(), 30)
	r.merge(newer)
	assert r.get() or { "" } == "three"
	assert newer.get() or { "" } == "three"

	mut reg_id := crdt.new_lwwregister_with_id[string]("rid".to_owned())
	reg_id.set("v")
	assert reg_id.id() == "rid"
	assert reg_id.get() or { "" } == "v"

	mut int_reg := crdt.new_lwwregister[int]()
	int_reg.set_with_timestamp(1, 10)
	mut int_newer := crdt.new_lwwregister[int]()
	int_newer.set_with_timestamp(2, 20)
	int_reg.merge(int_newer)
	assert int_reg.get() or { 0 } == 2

	mut list_reg := crdt.new_lwwregister[[]string]()
	list_reg.set_with_timestamp(["one".to_owned()], 10)
	mut list_newer := crdt.new_lwwregister[[]string]()
	list_newer.set_with_timestamp(["two".to_owned()], 20)
	list_reg.merge(list_newer)
	assert list_reg.get() or { []string{} } == ["two"]
	assert list_newer.get() or { []string{} } == ["two"]

	mut map_reg := crdt.new_lwwregister[map[string]string]()
	map_reg.set_with_timestamp({"k": "one".to_owned()}, 10)
	mut map_newer := crdt.new_lwwregister[map[string]string]()
	map_newer.set_with_timestamp({"k": "two".to_owned()}, 20)
	map_reg.merge(map_newer)
	assert (map_reg.get() or { map[string]string{} })["k"] == "two"
	assert (map_newer.get() or { map[string]string{} })["k"] == "two"
}
')!
	modes := [['-no-parallel'], []string{}]
	mut jobs := []thread os.Result{}
	for i, mode in modes {
		output := os.join_path(root, 'crdt_${i}')
		jobs << spawn os.exec([@VEXE, '-nocache', '-ownership', '-gc', 'none', ...mode, '-o', output,
			'run', source])
	}
	for i, out in jobs.wait() {
		mode := modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
	}
}
