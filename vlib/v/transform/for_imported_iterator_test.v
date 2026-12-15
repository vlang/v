module transform

import os

fn test_for_in_imported_immutable_iterator() ! {
	root := os.join_path(os.vtmp_dir(), 'for_imported_iterator_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'iterators'))!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'v.mod'), 'Module { name: "for_imported_iterator" }')!
	os.write_file(os.join_path(root, 'iterators', 'iterator.v'), '
module iterators

pub struct Result {
mut:
	idx int
pub:
	rows []int
}

pub fn (mut r Result) next() ?int {
	if r.idx >= r.rows.len {
		return none
	}
	defer { r.idx++ }
	return r.rows[r.idx]
}

pub fn collect(result Result) []int {
	mut values := []int{}
	for row in result {
		values << row
	}
	return values
}

pub fn collect_indexed(result Result) []int {
	mut values := []int{}
	for index, row in result {
		values << index + row
	}
	return values
}

pub fn collect_local() []int {
	result := Result{rows: [4, 5]}
	mut values := []int{}
	for row in result {
		values << row
	}
	return values
}
')!
	os.write_file(os.join_path(root, 'main.v'), '
import iterators

fn main() {
	result := iterators.Result{rows: [1, 2, 3]}
	assert iterators.collect(result) == [1, 2, 3]
	assert iterators.collect(result) == [1, 2, 3]
	assert iterators.collect_indexed(result) == [1, 3, 5]
	assert iterators.collect_local() == [4, 5]
	mut values := []int{}
	for row in result {
		values << row
	}
	assert values == [1, 2, 3]
}
')!
	result := os.exec([@VEXE, 'run', root])
	assert result.exit_code == 0, result.output
}
