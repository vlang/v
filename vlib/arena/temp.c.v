module arena

// Temp is the mark of a temporary scope in an arena, created by
// `Arena.temp_begin`. Pass it to `temp_end` to reclaim every allocation made
// after the mark, or to `temp_keep` to keep them. It is valid until it is ended
// or kept, or until its arena is reset or freed. Marks of one arena nest and
// must be ended in LIFO order.
@[noinit]
pub struct Temp {
	mark VArenaTempMark
}

// temp_begin starts a temporary scope in `a` and returns its mark. Everything
// allocated in `a` after it can be reclaimed together with `temp_end`. It does
// not allocate and does not change the used bytes.
@[must_use]
pub fn (mut a Arena) temp_begin() Temp {
	return Temp{
		mark: unsafe { v_arena_temp_begin(a.handle) }
	}
}

// temp_end reclaims all memory allocated in `a` after `t` and closes the scope.
// It panics when `t` is not the innermost open mark, was already ended or kept,
// belongs to another arena, or is stale because its arena was reset or freed.
// Memory allocated before the mark stays valid.
pub fn (mut a Arena) temp_end(t Temp) {
	unsafe { v_arena_temp_end(a.handle, t.mark) }
}

// temp_keep keeps the memory allocated in `a` since `t` and closes the scope.
// It changes no memory, but spends the mark, which cannot be ended afterward.
pub fn (mut a Arena) temp_keep(t Temp) {
	unsafe { v_arena_temp_keep(a.handle, t.mark) }
}
