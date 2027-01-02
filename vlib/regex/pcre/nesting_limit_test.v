import regex.pcre

// Deeply nested groups must return a compile error instead of overflowing the stack.
fn test_compile_limits_group_nesting_depth() {
	for n in [200, 20_000] {
		pat := '('.repeat(n) + 'a' + ')'.repeat(n)
		if _ := pcre.compile(pat) {
			assert false, 'n=${n}: expected a nesting depth error'
		}
	}
}
