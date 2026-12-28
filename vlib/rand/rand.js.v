module rand

import rand.wyrand

// init initializes the default RNG.
fn init() {
	// Avoid passing an implicit config object with missing fields in JavaScript.
	default_rng = &PRNG(&wyrand.WyRandRNG{})
}

fn internal_fill_buffer_from_set(mut _ PRNG, _ string, mut _ []u8) {
	panic('todo')
}

// fn internal_string_from_set(mut rng PRNG, charset string, len int) string {
fn internal_string_from_set(mut _ PRNG, charset string, len int) string {
	result := ''
	#
	#const characters = charset.str;
	#const charactersLength = characters.length;
	#for (let i = 0;i < len.val;i++)
	#result.str += characters.charAt(Math.random() * charactersLength);

	_ = charset
	_ = len

	return result
}

fn js_unix_milli() u64 {
	return u64(JS.eval('Date.now()'))
}

// Each half contributes at most 45 bits. Six bytes fit exactly in a JS number.
fn js_ulid_random() u64 {
	return u64(JS.eval('globalThis.crypto.getRandomValues(new Uint8Array(6)).reduce((n, b) => n * 256 + b, 0)'))
}

fn internal_ulid(unix_time_milli u64, rand_1 u64, rand_2 u64) string {
	// JavaScript bitwise operations truncate millisecond timestamps to 32 bits.
	return string(JS.eval('(() => {
		const alphabet = "0123456789ABCDEFGHJKMNPQRSTVWXYZ";
		let t = unix_time_milli, id = "";
		for (let i = 0; i < 10; i++) {
			id = alphabet[t % 32] + id;
			t = Math.floor(t / 32);
		}
		for (let n of [rand_1, rand_2]) {
			for (let i = 0; i < 9 && id.length < 26; i++) {
				id += alphabet[n % 32];
				n = Math.floor(n / 32);
			}
		}
		return id;
	})()'))
}

fn read_internal(mut rng PRNG, mut buf []u8) {
	for i in 0 .. buf.len {
		buf[i] = rng.u8()
	}
}
