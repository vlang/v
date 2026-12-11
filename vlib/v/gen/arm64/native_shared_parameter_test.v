module arm64

import os
import v.parser
import v.pref
import v.ssa
import v.ssa.optimize
import v.transform
import v.types

fn test_native_shared_parameters_preserve_caller_storage() {
	source := 'module main
fn C.exit(int)
struct State {
mut:
    n int
    other int
}
fn bump(state shared State) {
    lock state { state.n += 21 }
}
fn forward(state shared State) {
    bump(shared state)
}
fn snapshot(state shared State) State {
    rlock state { return state }
}
fn increment(value shared int) {
    lock value { value += 3 }
}
fn read(value shared int) int {
    rlock value { return value }
}
fn main() {
    shared state := State{other: 7}
    bump(shared state)
    forward(shared state)
    rlock state {
        if state.n != 42 || state.other != 7 { C.exit(1) }
    }
    copied := snapshot(shared state)
    if copied.n != 42 || copied.other != 7 { C.exit(2) }
    shared value := 4
    increment(shared value)
    if read(shared value) != 7 { C.exit(3) }
}
'
	path := os.join_path(os.vtmp_dir(), 'arm64_shared_parameter_${os.getpid()}.v')
	output := path.all_before_last('.')
	defer {
		os.rm(path) or {}
		os.rm(output) or {}
	}
	os.write_file(path, source)!
	for production in [false, true] {
		mut preferences := pref.new_preferences()
		preferences.backend = 'arm64'
		mut p := parser.Parser.new(preferences)
		mut a := p.parse_file(path)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := types.TypeChecker.new(a)
		tc.collect(a)
		tc.annotate_types()
		assert tc.errors.len == 0, tc.errors.str()
		transform.transform(mut a, tc)
		mut m := ssa.build_with_options(a, map[string]bool{}, tc, ssa.BuildOptions{
			target: ssa.TargetData{
				os:   'macos'
				arch: 'arm64'
			}
		})
		for name in ['bump', 'forward', 'snapshot', 'increment', 'read'] {
			functions := m.funcs.filter(it.name == name)
			assert functions.len == 1, name
			function := functions[0]
			assert function.params.len == 1, name
			param_type := m.values[function.params[0]].typ
			assert m.type_store.types[param_type].kind == .ptr_t, name
		}
		if production {
			optimize.optimize(mut m)
		}
		mut g := Gen.new(m)
		g.gen()
		$if macos && arm64 {
			g.write_and_link(output)
			result := os.exec([output])
			assert result.exit_code == 0, 'production=${production}: ${result.output}'
		}
	}
}
