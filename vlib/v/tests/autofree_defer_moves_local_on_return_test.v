// vtest vflags: -autofree -gc none
// A return runs the defers before it drops the function's locals. A local that a defer
// stores (`conn.s = saved`) belongs to its new owner, so the return must not free it.
struct Conn {
mut:
	s string
}

fn check(fail bool) ! {
	if fail {
		return error('bad')
	}
}

fn restore_on_return(mut conn Conn, fail bool) ! {
	saved := conn.s
	defer {
		conn.s = saved
	}
	if fail {
		return error('bad')
	}
}

fn restore_on_propagation(mut conn Conn, fail bool) ! {
	saved := conn.s
	defer {
		conn.s = saved
	}
	check(fail)!
}

fn restore_on_or_return(mut conn Conn, fail bool) !int {
	saved := conn.s
	defer {
		conn.s = saved
	}
	check(fail) or { return err }
	return 1
}

fn test_defer_stores_local_on_return() {
	mut c := Conn{
		s: 'abc'.repeat(3)
	}
	for _ in 0 .. 3 {
		for fail in [false, true] {
			restore_on_return(mut c, fail) or {}
			assert c.s == 'abcabcabc'
			restore_on_propagation(mut c, fail) or {}
			assert c.s == 'abcabcabc'
			n := restore_on_or_return(mut c, fail) or { 0 }
			assert n == if fail { 0 } else { 1 }
			assert c.s == 'abcabcabc'
		}
	}
}
