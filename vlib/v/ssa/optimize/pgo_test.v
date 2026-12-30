module optimize

import os
import v.parser
import v.pref
import v.ssa
import v.transform
import v.types

fn pgo_write_report(content string) !string {
	path := os.join_path(os.vtmp_dir(), 'pgo_report_${os.getpid()}.txt')
	os.write_file(path, content)!
	return path
}

fn test_parse_pgo_report() {
	path := pgo_write_report('        400  1.000ms  0.500ms      2500ns main__hot\n' +
		'         50  0.100ms  0.090ms      1000ns main__cold\n' +
		'\n' +
		'# comment\n')!
	defer { os.rm(path) or {} }
	data := parse_pgo_report(path)!
	assert data.calls['main__hot'] == 400
	assert data.calls['main__cold'] == 50
	assert data.max_calls == 400
	assert data.self_ns['main__hot'] > 499_000.0 && data.self_ns['main__hot'] < 501_000.0
	assert pgo_is_hot(&data, 'main__hot', .main)
	assert !pgo_is_hot(&data, 'hot', .builtin)
	assert !pgo_is_hot(&data, 'other.hot', .imported)
	assert !pgo_is_hot(&data, 'main__cold', .main)
	assert !pgo_is_hot(&data, 'main__missing', .main)
}

fn test_parse_pgo_report_missing_file_errors() {
	_ := parse_pgo_report(os.join_path(os.vtmp_dir(), 'no_such_pgo_${os.getpid()}.txt')) or { return }
	assert false, 'missing profile file must error'
}

fn test_parse_pgo_report_ignores_malformed_rows() {
	path := pgo_write_report('garbage\n' +
		' 42 1.0ms 0.1ms 23ns main__ok\n' +
		'not-a-number 1.0ms 0.1ms 23ns main__bad\n')!
	defer { os.rm(path) or {} }
	data := parse_pgo_report(path)!
	assert data.calls.len == 1
	assert data.calls['main__ok'] == 42
}

fn test_profile_inlines_hot_functions_by_source_module() {
	check_pgo_inline('main', '')!
	check_pgo_inline('builtin', '')!
	check_pgo_inline('probe', 'probe.')!
}

fn check_pgo_inline(mod_name string, prefix string) ! {
	path := pgo_write_report('400 1.000ms 0.500ms 2500ns ${mod_name}__hot\n')!
	source := path + '.v'
	defer {
		os.rm(path) or {}
		os.rm(source) or {}
	}
	// Keep the callee between the ordinary and doubled budgets.
	adds := ' + 1'.repeat(inline_budget)
	os.write_file(source, 'module ${mod_name}\nfn hot(x int) int { return x${adds} }\nfn caller() int { return hot(0) }')!
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.annotate_types()
	assert tc.errors.len == 0, tc.errors.str()
	transform.transform(mut a, tc)
	mut m := ssa.build_with_used(a, map[string]bool{}, tc)
	name := prefix + 'hot'
	fi := m.func_index[name] or { panic('missing SSA function ' + name) }
	caller := m.func_index[prefix + 'caller'] or { panic('missing caller') }
	_, reason := inline_function_cost(m, fi)
	assert reason == 'budget'
	mut data := parse_pgo_report(path)!
	cost, _ := inline_function_cost_with_pgo(m, fi, data)
	assert cost > inline_budget, mod_name
	data.calls[name] = 0
	_, exact_reason := inline_function_cost_with_pgo(m, fi, data)
	assert exact_reason == 'budget'
	data.calls.delete(name)
	inline_functions(mut m)
	assert pgo_calls_target(m, caller, fi)
	inline_functions_with_pgo(mut m, data)
	assert !pgo_calls_target(m, caller, fi), mod_name
}

fn pgo_calls_target(m &ssa.Module, caller int, target int) bool {
	for block in m.funcs[caller].blocks {
		for id in m.blocks[block].instrs {
			if callee := direct_callee(m, id) {
				if callee == target {
					return true
				}
			}
		}
	}
	return false
}
