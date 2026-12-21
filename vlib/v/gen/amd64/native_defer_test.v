module amd64

$if linux && amd64 {
	import os
	import v.parser
	import v.pref
	import v.ssa
	import v.types
}

fn test_native_scoped_defer() {
	$if linux && amd64 {
		source := r'module main
fn C.exit(int)
struct Log {
mut:
    v int
}
fn fn_defer_in_if(mut l Log) {
    if l.v >= 0 {
        defer(fn) { l.v = l.v * 10 + 2 }
    }
    l.v = l.v * 10 + 1
}
fn fn_defer_in_loop(mut l Log) {
    for _ in 0 .. 2 {
        defer(fn) { l.v = l.v * 10 + 3 }
    }
    l.v = l.v * 10 + 4
}
fn fn_defer_in_unsafe(mut l Log) {
    unsafe {
        defer(fn) { l.v = l.v * 10 + 5 }
    }
    l.v = l.v * 10 + 6
}
fn main() {
    mut flag := true
    mut log := 0
    if flag {
        defer { log += 100 }
    }
    log += 1
    if log != 101 { C.exit(1) }
    mut last := -1
    for i in 0 .. 3 {
        defer { last = i }
        if last != i - 1 { C.exit(2) }
    }
    mut broken := 0
    for i in 0 .. 3 {
        defer { broken += i + 1 }
        if i == 1 { break }
    }
    if broken != 3 { C.exit(3) }
    mut continued := 0
    for _ in 0 .. 3 {
        defer { continued += 1 }
        continue
    }
    if continued != 3 { C.exit(4) }
    mut blocked := 0
    {
        defer { blocked = 5 }
    }
    if blocked != 5 { C.exit(5) }
    mut matched := 0
    match 1 {
        1 { defer { matched = 7 } }
        else {}
    }
    if matched != 7 { C.exit(6) }
    mut in_if := Log{}
    fn_defer_in_if(mut in_if)
    if in_if.v != 12 { C.exit(7) }
    mut in_loop := Log{}
    fn_defer_in_loop(mut in_loop)
    mut first := in_loop.v
    for first >= 10 { first /= 10 }
    if first != 4 { C.exit(8) }
    mut in_unsafe := Log{}
    fn_defer_in_unsafe(mut in_unsafe)
    if in_unsafe.v != 65 { C.exit(9) }
}
'
		path := os.join_path(os.vtmp_dir(), 'amd64_scoped_defer_${os.getpid()}.v')
		output := path.all_before_last('.')
		os.write_file(path, source)!
		defer {
			os.rm(path) or {}
			os.rm(output) or {}
		}
		mut preferences := pref.new_preferences()
		preferences.backend = 'amd64'
		mut p := parser.Parser.new(preferences)
		mut a := p.parse_file(path)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := types.TypeChecker.new(a)
		tc.collect(a)
		tc.annotate_types()
		assert tc.errors.len == 0, tc.errors.str()
		m := ssa.build_with_used(a, map[string]bool{}, tc)
		mut g := Gen.new(m)
		g.gen()
		g.write_and_link(output)
		result := os.exec([output])
		assert result.exit_code == 0, 'exit ${result.exit_code}: ${result.output}'
	}
}
