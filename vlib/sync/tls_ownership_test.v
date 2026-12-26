// vtest ownership
// vtest vflags: -ownership
import sync

fn read_scoped_tls(i int) !int {
	mut key := sync.new_tls[int](i)!
	return key.get()
}

fn test_tls_keys_released_on_return() ! {
	// More than the native key limit on Linux, macOS and Windows.
	for i in 1 .. 2049 {
		assert read_scoped_tls(i)! == i
	}
}

fn test_explicit_tls_destroy_before_drop() ! {
	mut key := sync.new_tls[int](1)!
	key.destroy()!
	mut next := sync.new_tls[int](2)!
	key.destroy() or {
		assert err.msg().contains('already destroyed')
		assert next.get()! == 2
		return
	}
	assert false
}
