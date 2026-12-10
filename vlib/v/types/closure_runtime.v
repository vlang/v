module types

// closure_runtime_name resolves an internal `closure` module or symbol name.
// A project module with the same short name makes the loader retain the full
// `builtin.closure` identity. Its signatures are shared by worker checkers and
// retained in cached interfaces, before reachability and lowering run.
pub fn (tc &TypeChecker) closure_runtime_name(name string) string {
	if !isnil(tc) && 'builtin.closure.closure_init' in tc.fn_ret_types {
		if name == 'closure' {
			return 'builtin.closure'
		}
		return 'builtin.${name}'
	}
	return name
}
