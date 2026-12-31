module types

import os
import v.parser
import v.pref

const unselected_branch_source = "module main

fn changed() {
	\$if int is string {
		println({
			'a'
		})
	}
}

fn unchanged() {
	println({
		'a': 1
	})
}

fn main() {
	changed()
	unchanged()
}
"

fn missing_value_errors(source string, selected map[string]bool) ![]TypeError {
	path := os.join_path(os.vtmp_dir(), 'map_missing_values_${os.getpid()}.v')
	os.write_file(path, source)!
	defer { os.rm(path) or {} }
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_files([path])
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	if selected.len > 0 {
		tc.check_semantics_selected(selected)
	} else {
		tc.check_semantics_opt(false)
	}
	return tc.errors.filter(it.msg == 'expected `:` after map key')
}

// The check does not visit the unselected `$if` branch. A whole check and an incremental check
// of the changed function both report the entry without a value in it.
fn test_missing_map_value_in_unselected_branch_is_reported_by_each_check() {
	for selected in [map[string]bool{}, {
		'changed': true
	}] {
		errors := missing_value_errors(unselected_branch_source, selected)!
		assert errors.len == 1, '${selected}: ${errors}'
		assert errors[0].file.contains('map_missing_values_')
		assert errors[0].pos.is_valid()
		valid := unselected_branch_source.replace("'a'\n", "'a': 1\n")
		assert missing_value_errors(valid, selected)!.len == 0
	}
}

// A literal in a visited body is reported once, by the check itself.
fn test_missing_map_value_in_visited_body_is_reported_once() {
	source := unselected_branch_source.replace('int is string', 'int is int')
	for selected in [map[string]bool{}, {
		'changed': true
	}] {
		assert missing_value_errors(source, selected)!.len == 1
	}
}

// An incremental check leaves the functions that did not change alone.
fn test_incremental_check_searches_only_the_selected_functions() {
	assert missing_value_errors(unselected_branch_source, {
		'unchanged': true
	})!.len == 0
}
