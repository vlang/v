import crypto.secret

struct PanicCapture {
mut:
	msg   string
	key   []u8
	state [8]u8
}

fn capture_panic(f fn (mut PanicCapture), mut capture PanicCapture) {
	defer {
		if r := recover() {
			capture.msg = r
		}
	}
	f(mut capture)
}

fn test_zeroize_wipes_every_byte() {
	mut key := []u8{len: 64, init: u8(index + 1)}
	secret.zeroize(mut key)
	assert key.len == 64
	assert key.all(it == 0)
}

fn test_zeroize_empty_slice() {
	mut empty := []u8{}
	secret.zeroize(mut empty)
	assert empty.len == 0
}

fn test_zeroize_only_touches_the_given_subslice() {
	mut buf := []u8{len: 16, init: 0xaa}
	// unsafe: share memory with `buf` instead of cloning, to check the wipe stays in bounds.
	mut middle := unsafe { buf[4..12] }
	secret.zeroize(mut middle)
	assert buf[..4].all(it == 0xaa)
	assert buf[4..12].all(it == 0)
	assert buf[12..].all(it == 0xaa)
}

fn test_zero_value_scalar() {
	mut key := u64(0xdead_beef_cafe_babe)
	secret.zero_value(mut key)
	assert key == 0
	mut flag := true
	secret.zero_value(mut flag)
	assert !flag
}

fn test_zero_value_fixed_array() {
	mut state := [16]u8{init: 0xa5}
	secret.zero_value(mut state)
	for byte in state {
		assert byte == 0
	}
}

struct State {
	a u64
	b u32
	c f64
}

fn test_zero_value_struct() {
	mut state := State{
		a: 0x1122334455667788
		b: 0x99aabbcc
		c: 1.5
	}
	secret.zero_value(mut state)
	assert state.a == 0
	assert state.b == 0
	assert state.c == 0.0
}

fn wipe_forwarded_param[T](mut value T) {
	secret.zero_value(mut value)
}

fn test_zero_value_reaches_caller_storage() {
	mut key := u64(0x123456789abcdef0)
	wipe_forwarded_param(mut key)
	assert key == 0
}

fn test_wipe_memory_only_touches_size_bytes() {
	mut words := [u32(0x01020304), 0x05060708, 0x090a0b0c]
	// unsafe: `words` is a local fixed array with known writable size.
	unsafe { secret.wipe_memory(&words[1], usize(sizeof(u32))) }
	assert words == [u32(0x01020304), 0, 0x090a0b0c]
	unsafe { secret.wipe_memory(&words[0], 0) }
	assert words == [u32(0x01020304), 0, 0x090a0b0c]
}

fn test_with_secret_normal_return() ! {
	mut key := []u8{len: 32, init: 0x5a}
	total := secret.with_secret(mut key, fn (mut k []u8) !int {
		mut sum := 0
		for b in k {
			sum += int(b)
		}
		return sum
	})!
	assert total == 32 * 0x5a
	assert key.len == 32
	assert key.all(it == 0)
}

fn test_with_secret_early_error_return() {
	mut key := []u8{len: 24, init: 0x3c}
	secret.with_secret(mut key, fn (mut k []u8) !int {
		return error('aborted before use')
	}) or {
		assert err.msg() == 'aborted before use'
	}
	assert key.all(it == 0)
}

fn test_with_secret_panic_path() {
	mut capture := PanicCapture{
		key: []u8{len: 16, init: 0x77}
	}
	capture_panic(fn (mut c PanicCapture) {
		secret.with_secret(mut c.key, fn (mut k []u8) !int {
			panic('secret operation failed')
		}) or { panic(err) }
	}, mut capture)
	assert capture.msg.contains('secret operation failed')
	assert capture.key.all(it == 0)
}

fn test_with_two_secrets_normal_return() ! {
	mut a := []u8{len: 16, init: 0x11}
	mut b := []u8{len: 24, init: 0x22}
	sum := secret.with_two_secrets(mut a, mut b, fn (mut x []u8, mut y []u8) !int {
		return x.len + y.len
	})!
	assert sum == 40
	assert a.all(it == 0)
	assert b.all(it == 0)
}

fn test_with_two_secrets_early_error_return() {
	mut a := []u8{len: 16, init: 0x11}
	mut b := []u8{len: 24, init: 0x22}
	secret.with_two_secrets(mut a, mut b, fn (mut x []u8, mut y []u8) !int {
		return error('abort both')
	}) or {
		assert err.msg() == 'abort both'
	}
	assert a.all(it == 0)
	assert b.all(it == 0)
}

fn test_with_secret_value_normal_return() ! {
	mut state := [16]u8{init: 0x99}
	length := secret.with_secret_value(mut state, fn (mut s [16]u8) !int {
		return s.len
	})!
	assert length == 16
	for b in state {
		assert b == 0
	}
}

fn test_with_secret_value_panic_path() {
	mut capture := PanicCapture{
		state: [8]u8{init: 0x44}
	}
	capture_panic(fn (mut c PanicCapture) {
		secret.with_secret_value(mut c.state, fn (mut s [8]u8) !int {
			panic('state operation failed')
		}) or { panic(err) }
	}, mut capture)
	assert capture.msg.contains('state operation failed')
	for b in capture.state {
		assert b == 0
	}
}
