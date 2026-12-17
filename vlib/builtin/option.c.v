module builtin

@[typedef]
pub struct C.IError {
	_object voidptr
}

// free calls the concrete error's free method, when present, and releases its allocation.
// Empty errors and the shared none and error_sentinel values are left intact.
// The caller must own the error allocation and any payload released by its free method.
@[unsafe]
pub fn (ie &IError) free() {
	unsafe {
		cie := &C.IError(ie)
		free(cie._object)
	}
}
