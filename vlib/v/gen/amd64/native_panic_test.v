module amd64

$if linux && amd64 {
	import os
	import v.parser
	import v.pref
	import v.ssa
	import v.types
}

fn test_native_panic_unwind_and_recover() {
	$if linux && amd64 {
		source := r'module main
fn C.exit(int)
__global order int
fn deep() {
    panic("boom")
}
fn middle() int {
    defer {
        order = order * 10 + 1
    }
    return deep()
}
fn recoverer() int {
    defer {
        if msg := recover() {
            order = order * 10 + 2
            if msg != "boom" { C.exit(2) }
            if order != 12 { C.exit(3) }
        } else {
            C.exit(4)
        }
    }
    return middle()
}
fn main() {
    if recoverer() != 0 { C.exit(5) }
    C.exit(0)
}
'
		path := os.join_path(os.vtmp_dir(), 'amd64_panic_recover_${os.getpid()}.v')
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
		m := ssa.build_with_used(a, map[string]bool{
			'recover':   true
			'main':      true
			'recoverer': true
			'middle':    true
			'deep':      true
		}, tc)
		mut g := Gen.new(m)
		g.gen()
		g.write_and_link(output)
		result := os.exec([output])
		assert result.exit_code == 0, 'exit ${result.exit_code}: ${result.output}'
	}
}

fn test_native_unrecovered_panic_runs_defers_then_exits() {
	$if linux && amd64 {
		source := r'module main
fn deep() {
    panic("boom")
}
fn middle() {
    defer {
        println("middle defer")
    }
    deep()
}
fn uses_recover() ?string {
    return recover()
}
fn main() {
    middle()
    println("not reached")
}
'
		path := os.join_path(os.vtmp_dir(), 'amd64_panic_unrecovered_${os.getpid()}.v')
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
		m := ssa.build_with_used(a, map[string]bool{
			'recover':      true
			'main':         true
			'middle':       true
			'deep':         true
			'uses_recover': true
		}, tc)
		mut g := Gen.new(m)
		g.gen()
		g.write_and_link(output)
		result := os.exec([output])
		assert result.exit_code == 1, 'exit ${result.exit_code}: ${result.output}'
		assert result.output.contains('middle defer'), result.output
		assert !result.output.contains('not reached'), result.output
	}
}
