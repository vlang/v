module fix

import os
import v.flat

fn check_apply(src string, expected string) ! {
	got := apply(src, 'sample.v')!
	assert got == expected, 'expected:\n${expected}\ngot:\n${got}'
}

fn test_no_op() {
	src := "module main

fn main() {
	println('hello')
}
"
	found := fixes(src, 'sample.v')!
	assert found.len == 0
	check_apply(src, src)!
}

fn test_waitgroup_go_with_go_keyword() {
	src := "import sync

fn main() {
	mut wg := sync.new_waitgroup()
	wg.add(1)
	go fn [mut wg] () {
		println('work')
		wg.done()
	}()
	wg.wait()
}
"
	expected := "import sync

fn main() {
	mut wg := sync.new_waitgroup()
	wg.go(fn [mut wg] () {
		println('work')
	})
	wg.wait()
}
"
	found := fixes(src, 'sample.v')!
	assert found.len == 1
	assert found[0].line == 5
	assert found[0].message.contains('waitgroup_go')
	check_apply(src, expected)!
	// Applying twice is a no-op.
	check_apply(expected, expected)!
}

fn test_waitgroup_go_with_spawn_and_crlf() {
	src := 'import sync\r\n\r\nfn main() {\r\n\tmut wg := sync.new_waitgroup()\r\n\twg.add(1)\r\n\tspawn fn [mut wg] () {\r\n\t\twg.done()\r\n\t}()\r\n\twg.wait()\r\n}\r\n'
	expected := 'import sync\r\n\r\nfn main() {\r\n\tmut wg := sync.new_waitgroup()\r\n\twg.go(fn [mut wg] () {\r\n\t})\r\n\twg.wait()\r\n}\r\n'
	check_apply(src, expected)!
}

fn test_waitgroup_go_rejects_unsafe_shapes() {
	cases := [
		// Only add(1) is safe to fold into wg.go.
		'	wg.add(2)
	go fn () {
		wg.done()
	}()
',
		// An early return would skip wg.done() under wg.go's automatic done.
		'	wg.add(1)
	go fn () {
		if skip {
			return
		}
		wg.done()
	}()
',
		// Two done calls would cancel twice.
		'	wg.add(1)
	go fn () {
		wg.done()
		wg.done()
	}()
',
		// Deferred done is not the trailing statement.
		'	wg.add(1)
	go fn () {
		defer {
			wg.done()
		}
	}()
',
		// A comment between the two statements is preserved by refusing the edit.
		'	wg.add(1)
	// keep this note
	go fn () {
		wg.done()
	}()
',
		// A closure with parameters is not a fn().
		'	wg.add(1)
	go fn (mut wg sync.WaitGroup) {
		wg.done()
	}(mut wg)
',
		// wg.done() must be the last statement.
		"	wg.add(1)
	go fn () {
		wg.done()
		println('after')
	}()
",
	]
	for body in cases {
		src := 'import sync\n\nfn main() {\n\tmut wg := sync.new_waitgroup()\n' + body + '\twg.wait()\n}\n'
		found := fixes(src, 'sample.v')!
		assert found.len == 0, 'unexpected fix for:\n${src}'
		check_apply(src, src)!
	}
}

fn test_bool_compare() {
	src := "fn f(enabled bool, other fn () bool) {
	if enabled == true {
		println('on')
	}
	if enabled == false {
		println('off')
	}
	if true == enabled {
		println('yes')
	}
	if (enabled || other()) == false {
		println('no')
	}
}
"
	expected := "fn f(enabled bool, other fn () bool) {
	if enabled {
		println('on')
	}
	if !enabled {
		println('off')
	}
	if enabled {
		println('yes')
	}
	if !(enabled || other()) {
		println('no')
	}
}
"
	found := fixes(src, 'sample.v')!
	assert found.len == 4
	assert found[0].line == 2
	assert found[1].line == 5
	check_apply(src, expected)!
	check_apply(expected, expected)!
}

fn test_bool_compare_keeps_comments() {
	src := "fn f(enabled bool) {
	if enabled /* keep */ == true {
		println('on')
	}
}
"
	check_apply(src, src)!
}

fn test_apply_file_dry_run_and_write() {
	dir := os.join_path(os.vtmp_dir(), 'v_fix_test_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'sample.v')
	src := "fn f(enabled bool) {
	if enabled == true {
		println('on')
	}
}
"
	expected := "fn f(enabled bool) {
	if enabled {
		println('on')
	}
}
"
	os.write_file(path, src)!
	dry := apply_file(path, false)!
	assert dry.len == 1
	assert dry[0].path == path
	assert dry[0].line == 2
	assert os.read_file(path)! == src

	written := apply_file(path, true)!
	assert written.len == 1
	assert os.read_file(path)! == expected

	again := apply_file(path, true)!
	assert again.len == 0
	assert os.read_file(path)! == expected
}

fn test_overlapping_edits_are_skipped() {
	source := 'abcdefghij'
	edits := [
		Edit{
			start:       1
			end:         5
			replacement: 'X'
			message:     'first'
		}
		Edit{
			start:       3
			end:         7
			replacement: 'Y'
			message:     'overlap'
		}
		Edit{
			start:       7
			end:         9
			replacement: 'Z'
			message:     'later'
		}
		Edit{
			start:       -1
			end:         2
			replacement: 'bad'
			message:     'out of range'
		}
	]
	merged := merge_edits(edits, source)
	assert merged.len == 2
	assert apply_edits(source, merged) == 'aXfgZj'
}

fn test_nested_fixes_do_not_overlap() {
	src := 'import sync

fn main() {
	mut wg := sync.new_waitgroup()
	mut wg2 := sync.new_waitgroup()
	wg.add(1)
	go fn [mut wg, mut wg2] () {
		wg2.add(1)
		go fn [mut wg2] () {
			wg2.done()
		}()
		wg.done()
	}()
	wg.wait()
	wg2.wait()
}
'
	expected := 'import sync

fn main() {
	mut wg := sync.new_waitgroup()
	mut wg2 := sync.new_waitgroup()
	wg.go(fn [mut wg, mut wg2] () {
		wg2.add(1)
		go fn [mut wg2] () {
			wg2.done()
		}()
	})
	wg.wait()
	wg2.wait()
}
'
	// Only the outer, earlier edit is applied; the nested one is skipped.
	check_apply(src, expected)!
	// The remaining inner pattern is modernized on a second pass.
	second_pass := 'import sync

fn main() {
	mut wg := sync.new_waitgroup()
	mut wg2 := sync.new_waitgroup()
	wg.go(fn [mut wg, mut wg2] () {
		wg2.go(fn [mut wg2] () {
		})
	})
	wg.wait()
	wg2.wait()
}
'
	check_apply(expected, second_pass)!
}

struct StringUpgradeFixer {}

fn (f StringUpgradeFixer) name() string {
	return 'string_upgrade'
}

fn (f StringUpgradeFixer) edits(a &flat.FlatAst, source string) []Edit {
	mut out := []Edit{}
	for raw_id in a.file_node_ids {
		collect_string_upgrades(a, source, flat.NodeId(raw_id), mut out)
	}
	return out
}

fn collect_string_upgrades(a &flat.FlatAst, source string, id flat.NodeId, mut out []Edit) {
	if int(id) < 0 || int(id) >= a.nodes.len {
		return
	}
	node := a.node(id)
	if node.kind == .string_literal && node.value == 'OLD' {
		out << Edit{
			start:       int(node.pos.offset)
			end:         int(node.pos.end)
			replacement: "'NEW'"
			message:     'replace OLD with NEW'
		}
	}
	for child in a.children_of(node) {
		collect_string_upgrades(a, source, child, mut out)
	}
}

fn test_registry_accepts_custom_fixer() {
	src := "fn main() {\n\tprintln('OLD')\n}\n"
	expected := "fn main() {\n\tprintln('NEW')\n}\n"
	got := default_registry().with(StringUpgradeFixer{}).apply(src, 'sample.v')!
	assert got == expected, got
}
