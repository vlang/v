module c

fn (g &FlatGen) closure_runtime_fn_c_name(name string) string {
	return g.fn_c_name_in_module(g.tc.closure_runtime_name('closure'), name)
}

fn (g &FlatGen) closure_runtime_state_c_name() string {
	return g.global_c_name(g.tc.closure_runtime_name('closure.g_closure'))
}

// Keep ordinary calls on the literal-name fast path; resolving the runtime
// module is only necessary for a possible compiler-generated closure call.
fn (g &FlatGen) is_closure_create_with_data_name(name string) bool {
	match name {
		'closure.closure_create_with_data', 'closure__closure_create_with_data' {
			return g.tc.closure_runtime_name('closure') == 'closure'
		}
		'builtin.closure.closure_create_with_data', 'builtin__closure__closure_create_with_data' {
			return g.tc.closure_runtime_name('closure') == 'builtin.closure'
		}
		else {
			return false
		}
	}
}
