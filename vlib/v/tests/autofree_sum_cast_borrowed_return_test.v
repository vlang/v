// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree
@[has_globals]
module main

// `return Sum(value)`, where `value` is the payload of a field of a parameter,
// returns a copy, as `return value` does. The caller frees its argument. This
// includes a `value` that is itself a sum type (a variant of `Sum`).
__global freed_sum int

struct Test {
	a int
}

fn (t &Test) free() {
	unsafe {
		freed_sum += t.a
	}
}

fn (t &Test) clone() Test {
	return Test{t.a * 10}
}

struct Other {
	x int
}

type Value = Other | Test

struct Holder {
	test ?Test
}

struct Third {
	y int
}

type Inner = Test | Third

type Outer = Inner | Other

struct InnerHolder {
	inner ?Inner
}

fn from_inner(holder InnerHolder) !Outer {
	if inner := holder.inner {
		return Outer(inner)
	}
	return error('none')
}

fn run_inner() {
	holder := InnerHolder{Inner(Test{100})}
	value := from_inner(holder) or { panic(err) }
	if value is Inner {
		if value is Test {
			assert value.a == 1000
		}
	}
}

fn from(holder Holder) !Value {
	if test := holder.test {
		return Value(test)
	}
	return error('none')
}

fn run() {
	holder := Holder{Test{1}}
	value := from(holder) or { panic(err) }
	if value is Test {
		assert value.a == 10
	}
}

fn test_sum_cast_borrowed_return() {
	unsafe {
		freed_sum = 0
	}
	run()
	assert unsafe { freed_sum } == 11
	unsafe {
		freed_sum = 0
	}
	run_inner()
	assert unsafe { freed_sum } == 1100
}
