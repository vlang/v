module eval

import os
import v.parser

fn test_eval_goto_scanner_and_active_scopes_match_checked_native_execution() {
	source := '
struct Scanner {
	src string
mut:
	offset int
	after_dot bool
}
fn (mut s Scanner) scan() u8 {
	follows_dot := s.after_dot
	s.after_dot = false
	start:
	for s.offset < s.src.len && s.src[s.offset] in [` `, `\\n`] { s.offset++ }
	if s.offset >= s.src.len { return 0 }
	c := s.src[s.offset]
	s.offset++
	if c == `/` {
		if s.offset < s.src.len && s.src[s.offset] == `/` {
			for s.offset < s.src.len && s.src[s.offset] != `\\n` { s.offset++ }
			unsafe { goto start }
		}
	}
	return if follows_dot && c == `x` { `X` } else { c }
}
fn loops() {
	mut seen := 0
	unsafe { goto named }
	assert false
	named: for item in [1, 2, 3] {
		for {
			if item == 1 { continue named }
			seen = item
			break named
		}
	}
	assert seen == 2
	mut post := 0
	for ; post < 3; post++ {
		for _ in 0 .. 3 {
			if seen == 2 { unsafe { goto after_for } }
		}
	}
	after_for:
	assert post == 0
	for _ in [1, 2] { seen++; unsafe { goto after_array } }
	after_array:
	assert seen == 3
	for _, _ in {"a": 1, "b": 2} { seen++; unsafe { goto after_map } }
	after_map:
	assert seen == 4
	for _ in "ab" { seen++; unsafe { goto after_string } }
	after_string:
	assert seen == 5
}
fn scoped_defers(mut events []int) {
	defer { events << 9 }
	if events.len == 0 {
		defer { events << 8 }
		events << 1
		unsafe { goto after }
	}
	after:
	events << 2
}
fn backward_defer(mut events []int) {
	mut count := 0
	again:
	defer { events << 7 }
	local := count
	events << local
	count++
	if count < 3 { unsafe { goto again } }
}
fn forward_defer(mut events []int) {
	unsafe { goto finish }
	defer { events << 5 }
	finish:
	events << 4
}
fn backward_before_defer(mut events []int) {
	mut count := 0
	again:
	if count == 1 { return }
	defer { events << 99 }
	count++
	unsafe { goto again }
}
fn function_defers(mut events []int) {
	mut count := 0
	again:
	if count < 3 {
		defer(fn) { events << 6 }
		count++
		unsafe { goto again }
	}
}
fn mixed_defers(mut events []int) {
	defer { events << 3 }
	mut count := 0
	again:
	if count < 2 {
		defer(fn) { events << 1 }
		defer(fn) { events << 2 }
		count++
		unsafe { goto again }
	}
	defer { events << 4 }
}
fn function_defer_source_order(mut events []int) {
	mut count := 0
	unsafe { goto second }
	first:
	if count < 2 {
		defer(fn) { events << 1 }
		count++
	}
	unsafe { goto finish }
	second:
	if count == 0 {
		defer(fn) { events << 2 }
		count++
	}
	unsafe { goto first }
	finish:
	assert count == 2
}
fn local_identity() {
	mut saved := &int(unsafe { nil })
	mut count := 0
	again:
	mut local := count
	if count == 0 {
		unsafe { saved = &local }
	} else {
		assert unsafe { *saved } == count
	}
	count++
	if count < 3 { unsafe { goto again } }
	assert unsafe { *saved } == 2
}
fn main() {
	mut scanner := Scanner{src: " // first\\n // second\\n x y", after_dot: true}
	assert scanner.scan() == `X`
	assert !scanner.after_dot
	assert scanner.scan() == `y`
	assert scanner.scan() == 0
	loops()
	mut events := []int{}
	scoped_defers(mut events)
	assert events == [1, 2, 9]
	events.clear()
	backward_defer(mut events)
	assert events == [0, 1, 2, 7]
	events.clear()
	forward_defer(mut events)
	assert events == [4, 5]
	events.clear()
	backward_before_defer(mut events)
	assert events.len == 0
	function_defers(mut events)
	assert events == [6, 6, 6]
	events.clear()
	mixed_defers(mut events)
	assert events == [2, 2, 1, 1, 4, 3], "mixed defers: " + events.str()
	events.clear()
	function_defer_source_order(mut events)
	assert events == [2, 1], "function defer source order: " + events.str()
	local_identity()
	println("goto passed")
}
'
	dir := os.join_path(os.vtmp_dir(), 'eval_goto_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	file := os.join_path(dir, 'main.v')
	os.write_file(file, source) or { panic(err) }
	compiled := os.exec([@VEXE, '-silent', '-no-parallel', '-no-prealloc', '-cc', @CCOMPILER, '-gc',
		'none', 'run', file])
	assert compiled.exit_code == 0, compiled.output
	mut e := create()
	e.run_text(source) or { panic(err.msg() + '\n' + e.stdout()) }
	assert e.stdout() == compiled.output
	assert e.stdout() == 'goto passed\n'
}

fn test_eval_goto_reports_unknown_and_inactive_targets_at_function_boundaries() {
	for source, message in {
		'fn main() { unsafe { goto missing } }':                                         'unknown goto label `missing`'
		'fn main() { unsafe { goto inner }; if false { inner: println("unreached") } }': 'goto into inactive scope at label `inner`'
		'fn jump() { unsafe { goto outer } } fn main() { outer: jump() }':               'unknown goto label `outer` in `main.jump`'
		'fn main() { outer: callback := fn () { unsafe { goto outer } }; callback() }':  'unknown goto label `outer` in `anonymous function`'
	} {
		mut e := create()
		e.run_text(source) or {
			assert err.msg().contains(message), err.msg()
			continue
		}
		assert false, 'goto escaped its function or entered an inactive scope'
	}
}

fn test_eval_goto_is_explicitly_unavailable_to_vmeta() {
	mut e := create()
	mut p := parser.Parser.new(&e.prefs)
	a := p.parse_text('goto_comptime.v', '
fn answer() int {
	unsafe { goto finish }
	finish:
	return 42
}
const result = answer()
')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	e.prepare_comptime(a) or { panic(err) }
	for node in a.nodes {
		if node.kind == .const_field && node.value == 'result' {
			e.evaluate_comptime(a.child(&node, 0), 'main', 'goto_comptime.v', 0) or {
				assert err.msg().contains('vmeta: goto is not available at compile time'), err.msg()
				return
			}
			assert false, 'compile-time goto unexpectedly executed'
		}
	}
	assert false, 'test did not evaluate its constant'
}

fn test_eval_goto_in_implicit_main_retains_the_active_scope() {
	mut e := create()
	e.run_text('
mut count := 0
again:
count++
if count < 3 { unsafe { goto again } }
println(count)
') or { panic(err) }
	assert e.stdout() == '3\n'
}
