module json2

// Field metadata is shared for the lifetime of the process. Its storage must not
// belong to the scoped allocator active when a type is first encoded or decoded.
@[manualfree]
fn field_cache_array[T](len int) []T {
	// The immutable cache owns this scanned heap buffer; it is never grown or freed.
	return unsafe {
		[]T(array{
			data:         vcalloc_heap(len * int(sizeof(T)))
			len:          len
			cap:          len
			element_size: int(sizeof(T))
			flags:        .nogrow | .nofree
		})
	}
}

@[manualfree]
fn field_cache_string(value string) string {
	if value.len == 0 {
		return ''
	}
	// Keep renamed keys alive independently of temporary attribute strings.
	unsafe {
		data := vcalloc_heap(value.len + 1)
		vmemcpy(data, value.str, value.len)
		return tos(data, value.len)
	}
}

@[manualfree]
fn field_cache_compact_key(key string) string {
	// Build the punctuation and key in one persistent, zero-terminated allocation.
	unsafe {
		data := vcalloc_heap(key.len + 5)
		data[0] = `,`
		data[1] = `"`
		vmemcpy(data + 2, key.str, key.len)
		data[key.len + 2] = `"`
		data[key.len + 3] = `:`
		return tos(data, key.len + 4)
	}
}
