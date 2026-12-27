module subtle

// value_barrier returns `x`, after storing it in a volatile variable and reading it back.
// The C compiler must do both. When `v` builds with GCC, Clang or MSVC, the function is marked
// so that the compiler does not inline it: a caller then has only the result of a call. The
// compiler is then kept from working out that a mask built from the result is 0 or all ones,
// and from turning the masked selection that uses it back into a branch on a secret.
// The value is written to the stack, where it stays until that memory is used again.
// The module's README lists, under "Limits", what was checked and what is not promised.
@[noinline]
pub fn value_barrier(x u64) u64 {
	mut volatile r := x
	return r
}
