// A function value's C typedef must use the backing type of an enum, just as a
// function definition does. Without it every bit above 32 is truncated to `int`.

enum Wide as u64 {
	low  = 1
	high = 1099511627776
}

@[flag]
enum Perms as u64 {
	read  = 0
	write = 40
}

enum Small as u8 {
	a = 1
	b = 200
}

type WideHook = fn (x Wide) u64

struct Handler {
	on_value fn (x Wide) u64 = unsafe { nil }
}

struct CallbackHolder {
	hook &WideHook = unsafe { nil }
}

struct Fields {
mut:
	small Small
	next  u8 = 7
	more  u8 = 9
}

fn wide_value(w Wide) u64 {
	return u64(w)
}

fn test_backed_enum_through_fn_values() {
	anon := fn (x Wide) u64 {
		return u64(x)
	}
	assert anon(.high) == 1099511627776

	returning := fn (x Wide) Wide {
		return x
	}
	assert u64(returning(.high)) == 1099511627776

	alias := WideHook(wide_value)
	assert alias(.high) == 1099511627776

	handler := Handler{
		on_value: wide_value
	}
	assert handler.on_value(.high) == 1099511627776

	offset := u64(1)
	closure := fn [offset] (x Wide) u64 {
		return u64(x) + offset
	}
	assert closure(.high) == 1099511627777
}

fn test_backed_enum_through_callback_pointer_field() {
	mut holder := CallbackHolder{
		hook: &wide_value
	}
	assert holder.hook(.high) == 1099511627776

	callback := WideHook(wide_value)
	holder = CallbackHolder{
		hook: &callback
	}
	assert holder.hook(.high) == 1099511627776
}

fn test_flag_enum_through_fn_value() {
	check := fn (p Perms) bool {
		return p == .write
	}
	assert check(.write)
	assert !check(.read)
}

fn test_mut_backed_enum_pointer_through_fn_value() {
	set_small := fn (mut s Small) {
		s = .b
	}
	mut fields := Fields{}
	set_small(mut fields.small)
	assert fields.small == .b
	assert fields.next == 7
	assert fields.more == 9
}
