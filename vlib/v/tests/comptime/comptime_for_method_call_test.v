import os

struct Foo {}

fn (f Foo) a() int {
	return 1
}

fn (f Foo) b() int {
	return 2
}

fn test_comptime_for_method_call() {
	f := Foo{}
	mut rets := []string{}

	$for method in Foo.methods {
		x := f.$method()

		println(x)
		println(x.str())
		println('${x}')

		rets << x.str()
		rets << '${x}'
	}
	assert rets.len == 4
	assert rets[0] == '1'
	assert rets[1] == '1'
	assert rets[2] == '2'
	assert rets[3] == '2'
}

struct S1 {}

fn test_comptime_for_method_call_str() {
	s1 := S1{}
	mut rets := []string{}

	$for method in S1.methods {
		println(s1.$method('ll'))
		rets << s1.$method('ll').str()
	}
	assert rets.len == 4
	assert rets[0] == '7'
	assert rets[1] == '7.7'
	assert rets[2] == 'foo'
	assert rets[3] == 'true'
}

fn (t S1) m1(s string) int {
	return 7
}

fn (t S1) m2(s string) f64 {
	return 7.7
}

fn (t S1) m3(s string) string {
	return 'foo'
}

fn (t S1) m4(s string) bool {
	return true
}

struct Dummy {}

fn (d Dummy) sample(file_name string) {
	println(file_name)
}

fn test_comptime_for_method_call_with_args() {
	$for method in Dummy.methods {
		if os.args.len > 1 {
			d := Dummy{}
			d.$method(...os.args)
		}
	}
	assert true
}

struct SpreadReceiver {
mut:
	total int
}

fn (d SpreadReceiver) add(value int) int {
	return d.total + value
}

fn (mut d SpreadReceiver) update(value int) int {
	d.total += value
	return d.total
}

fn test_comptime_spread_keeps_receiver_declared_inside_runtime_branch() {
	$for method in SpreadReceiver.methods {
		if os.args.len > 0 {
			mut d := SpreadReceiver{ total: 40 }
			args := ['5']
			result := d.$method(...args)
			assert result == 45
			if method.name == 'update' {
				assert d.total == 45
			} else {
				assert d.total == 40
			}
			mut array := SpreadReceiver{ total: 40 }
			shadow_result := array.$method(...args)
			assert shadow_result == 45
			if method.name == 'update' {
				assert array.total == 45
			} else {
				assert array.total == 40
			}
		}
	}
}

struct ClosureReceiver {}

fn (f ClosureReceiver) foo() string {
	return 'foo'
}

fn (f ClosureReceiver) bar() string {
	return 'bar'
}

struct NamedFoo {
	name string
}

fn (f NamedFoo) foo() string {
	return 'foo ${f.name}'
}

fn (f NamedFoo) bar() string {
	return 'bar ${f.name}'
}

fn test_comptime_method_call_from_closure() {
	f := ClosureReceiver{}
	mut results := []string{}
	$for method in ClosureReceiver.methods {
		x := fn [method, f] () string {
			return f.$method()
		}
		results << x()
	}
	assert results[0] == 'foo'
	assert results[1] == 'bar'
}

fn test_comptime_method_value() {
	f := NamedFoo{'rabbit'}
	mut results := []string{}
	$for method in NamedFoo.methods {
		x := f.$(method)
		results << x()
	}
	assert results[0] == 'foo rabbit'
	assert results[1] == 'bar rabbit'
}

@[heap]
struct MethodMapApp {
	prefix string
}

fn (app &MethodMapApp) alpha() string {
	return '${app.prefix}:alpha'
}

fn (app &MethodMapApp) beta() string {
	return '${app.prefix}:beta'
}

fn build_method_map[T](app &T) map[string]fn () string {
	mut syms := map[string]fn () string{}
	$for method in T.methods {
		syms[method.name] = app.$(method.name)
	}
	return syms
}

fn test_comptime_method_value_map() {
	app := MethodMapApp{'ctx'}
	syms := build_method_map(app)
	assert syms['alpha']() == 'ctx:alpha'
	assert syms['beta']() == 'ctx:beta'
}
