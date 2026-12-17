struct Test {}

fn (test Test) v() {
	println('Test.v()')
}

fn (test Test) i() int {
	return 4
}

fn (test Test) s() string {
	return 'test'
}

fn (test Test) s2() string {
	return 'Two'
}

fn test_string_identifier() {
	test := Test{}
	sv := 'v'
	test.$sv()
	si := 'i'
	ri := test.$si()
	assert ri == 4
	ss := 's'
	rs := test.$ss()
	assert rs == 'test'
}

fn test_for_methods() {
	test := Test{}
	mut r := ''
	$for method in Test.methods {
		// currently the checker thinks all $method calls return string
		$if method.return_type is string {
			v := test.$method()
			r += v.str()
			if method.name == 's' {
				assert method.location.replace('\\', '/').ends_with('vlib/v/tests/comptime/comptime_call_test.v:11:15')
			} else if method.name == 's2' {
				assert method.location.replace('\\', '/').ends_with('vlib/v/tests/comptime/comptime_call_test.v:15:15')
			}
		} $else $if method.return_type is int {
			// TODO
			// v := test.$method()
			v := '?'
			r += v.str()
			assert method.name == 'i'
			assert method.location.replace('\\', '/').ends_with('vlib/v/tests/comptime/comptime_call_test.v:7:15')
		} $else {
			// no return type
			test.$method()
			assert method.name == 'v'
			assert method.location.replace('\\', '/').ends_with('vlib/v/tests/comptime/comptime_call_test.v:3:15')
		}
	}
	assert r == '?testTwo'
}

struct S1 {}

fn (t S1) rep(s string, i int) string {
	return s.repeat(i)
}

fn test_methods_arg() {
	s1 := S1{}
	$for method in S1.methods {
		arr := ['!', '3']
		r := s1.$method(...arr)
		assert r == '!!!'
	}
}

// A comptime method call forwards the caller's own `mut` params with `mut`,
// like any other call. The checker used to reject it ("cannot use `&[]u8` as
// `&&[]u8`") when the call was returned or used as a statement in a
// non-generic function. Only a `mut x &T` param makes a `mut` argument a type
// error: see vlib/v/checker/tests/comptime_call_method_mut_pointer_err.vv.
struct Sink {}

struct Counter {
mut:
	n int
}

fn (s &Sink) write(x int, mut out []u8) int {
	out << u8(`a` + x)
	return out.len
}

fn (s &Sink) bump(mut c Counter) int {
	c.n += 10
	return c.n
}

// The call returned, as a router's dispatch does.
fn return_write(app &Sink, mut out []u8) int {
	$for method in Sink.methods {
		$if method.name == 'write' {
			return app.$method(1, mut out)
		}
	}
	return -1
}

fn return_bump(app &Sink, mut c Counter) int {
	$for method in Sink.methods {
		$if method.name == 'bump' {
			return app.$method(mut c)
		}
	}
	return -1
}

// The call as a statement, its result unused.
fn call_each(app &Sink, mut out []u8, mut c Counter) {
	$for method in Sink.methods {
		$if method.name == 'write' {
			app.$method(2, mut out)
		} $else $if method.name == 'bump' {
			app.$method(mut c)
		}
	}
}

// A plain `mut` local passed with `mut` (also rejected before), as a statement
// and returned.
fn write_local(app &Sink) string {
	mut out := []u8{}
	$for method in Sink.methods {
		$if method.name == 'write' {
			app.$method(5, mut out)
		}
	}
	return out.bytestr()
}

fn return_local_write(app &Sink) int {
	mut out := []u8{}
	$for method in Sink.methods {
		$if method.name == 'write' {
			return app.$method(6, mut out)
		}
	}
	return -1
}

// Forms that compiled before: the call inside an expression, and any call in
// a generic function.
fn add_write(app &Sink, mut out []u8) int {
	mut total := 0
	$for method in Sink.methods {
		$if method.name == 'write' {
			total += app.$method(3, mut out)
		}
	}
	return total
}

fn return_write_generic[T](app &T, mut out []u8) int {
	$for method in T.methods {
		$if method.name == 'write' {
			return app.$method(4, mut out)
		}
	}
	return -1
}

fn test_returned_call_forwards_mut_params() {
	mut out := []u8{}
	mut c := Counter{1}
	assert return_write(&Sink{}, mut out) == 1
	assert return_bump(&Sink{}, mut c) == 11
	// the callee changed the caller's values, not copies
	assert out.bytestr() == 'b'
	assert c.n == 11
}

fn test_statement_call_forwards_mut_params() {
	mut out := []u8{}
	mut c := Counter{1}
	call_each(&Sink{}, mut out, mut c)
	assert out.bytestr() == 'c'
	assert c.n == 11
}

fn test_expression_and_generic_calls_forward_mut_params() {
	mut out := []u8{}
	assert add_write(&Sink{}, mut out) == 1
	assert return_write_generic(&Sink{}, mut out) == 2
	assert out.bytestr() == 'de'
}

fn test_calls_take_mut_locals() {
	assert return_local_write(&Sink{}) == 1
	assert write_local(&Sink{}) == 'f'
}

struct Dummy {}

fn (d Dummy) sample(x int) int {
	return x + 1
}

fn test_comptime_call_with_slice_args() {
	args := ['0', '5']
	$for method in Dummy.methods {
		if args.len > 1 {
			assert Dummy{}.$method(...args[1..]) == 6

			tmp := args[1..]
			assert Dummy{}.$method(...tmp) == 6
		}
	}
}

struct SpreadContext {
mut:
	response string
}

struct SpreadApp {}

fn (app &SpreadApp) index(mut ctx SpreadContext) {
	ctx.response = 'index'
}

fn (app &SpreadApp) one(mut ctx SpreadContext, number int) {
	ctx.response = '${number}'
}

fn (app &SpreadApp) many(mut ctx SpreadContext, name string, number int) {
	ctx.response = '${name}: ${number}'
}

fn dispatch_spread_generic[T](app &T, mut ctx SpreadContext, name string, args []string) {
	$for method in T.methods {
		if method.name == name {
			app.$method(mut ctx, ...args)
			return
		}
	}
}

fn dispatch_spread_concrete(app &SpreadApp, mut ctx SpreadContext, name string, args []string) {
	$for method in SpreadApp.methods {
		if method.name == name {
			app.$method(mut ctx, ...args)
			return
		}
	}
}

fn test_generic_reflected_method_spread_args() {
	app := &SpreadApp{}
	mut ctx := SpreadContext{}
	dispatch_spread_generic(app, mut ctx, 'index', []string{})
	assert ctx.response == 'index'
	dispatch_spread_generic(app, mut ctx, 'one', ['42'])
	assert ctx.response == '42'
	dispatch_spread_generic(app, mut ctx, 'many', ['V', '3'])
	assert ctx.response == 'V: 3'
}

fn test_concrete_reflected_method_spread_args() {
	app := &SpreadApp{}
	mut ctx := SpreadContext{}
	dispatch_spread_concrete(app, mut ctx, 'index', []string{})
	assert ctx.response == 'index'
	dispatch_spread_concrete(app, mut ctx, 'one', ['42'])
	assert ctx.response == '42'
	dispatch_spread_concrete(app, mut ctx, 'many', ['V', '3'])
	assert ctx.response == 'V: 3'
}

struct SpreadPointerApp {}

fn (app &SpreadPointerApp) replace(mut ctx &SpreadContext) {
	ctx = &SpreadContext{
		response: 'replacement'
	}
}

fn dispatch_spread_mut_pointer_generic[T](app &T, mut p &SpreadContext, args []string) {
	$for method in T.methods {
		$if method.name == 'replace' {
			app.$method(mut p, ...args)
		}
	}
}

fn test_generic_reflected_method_spread_mut_pointer_arg() {
	app := &SpreadPointerApp{}
	mut p := &SpreadContext{
		response: 'original'
	}
	original := p
	dispatch_spread_mut_pointer_generic(app, mut p, []string{})
	assert p.response == 'replacement'
	assert original.response == 'original'
	assert voidptr(p) != voidptr(original)
}

struct Foo {}

fn (f Foo) a() string {
	return 'method_a'
}

fn (f Foo) b() string {
	return 'method_b'
}

fn test_comptime_call_in_fn_call() {
	f := Foo{}

	mut rets := []string{}

	$for method in Foo.methods {
		x := f.$method()
		println(x)
		println(f.$method())
		rets << get_string(f.$method())
	}
	assert rets.len == 2
	assert rets[0] == 'method_a'
	assert rets[1] == 'method_b'
}

fn get_string(s string) string {
	return s
}

type Any = string | int

fn (m map[string]Any) to_toml() string {
	mut t := ''
	return t
}

fn test_comptime_call_on_map_receiver() {
	mut doc := map[string]Any{}
	_ := encode(doc)
}

fn encode[T](typ T) string {
	$for method in T.methods {
		$if method.name == 'to_toml' {
			return typ.$method()
		}
	}
	mp := encode_struct[T](typ)
	return mp.to_toml()
}

fn encode_struct[T](typ T) map[string]Any {
	mut mp := map[string]Any{}
	return mp
}

pub struct App {
}

pub fn (mut app App) app_index() ! {
	return error('hhh')
}

pub fn (mut app App) no_error() {
}

fn test_comptime_call_with_or_block() {
	mut app := App{}
	mut ret2 := ''
	$for method in App.methods {
		$if method.is_pub {
			app.$method() or { ret2 = err.msg() }
			dump(ret2)
		}
	}
	assert ret2 == 'hhh'
}
