import os

$if windows {
	import v.fixturetest
}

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
	assert unsafe { syms['alpha']() } == 'ctx:alpha'
	assert unsafe { syms['beta']() } == 'ctx:beta'
}

struct App {}

type AliasApp = App

fn (app AliasApp) alias_method() int {
	return 1
}

fn (app App) parent_method() int {
	return 2
}

fn collect_method_names[T]() []string {
	mut names := []string{}
	$for method in T.methods {
		names << method.name
	}
	return names
}

fn test_comptime_for_alias_methods_includes_alias_and_parent_methods() {
	names := collect_method_names[AliasApp]()
	assert 'alias_method' in names
	assert 'parent_method' in names
}

struct Struct1 {
	num f64
}

fn (mut s Struct1) do_thing(a f32, b voidptr) bool {
	return false
}

fn register[T]() []string {
	mut args := []string{}
	$for method in T.methods {
		$for arg in method.params {
			$if arg.typ is f32 {
				args << 'f32: ${arg.name} ${typeof(arg.typ).name}'
			} $else $if arg.typ is voidptr {
				args << '&void: ${arg.name} ${typeof(arg.typ).name}'
			} $else {
			}
		}
	}
	return args
}

pub fn test_main() {
	args := register[Struct1]()
	assert args[0] == 'f32: a f32'
	assert args[1] == '&void: b voidptr'
}

// Regression test for https://github.com/vlang/v/issues/27076 —
// `$for method in field.methods` inside `$for field in T.fields` evaluated
// `$if method.name == ...` against an empty method name and dropped the body.

struct Comp1 {
mut:
	a int
}

fn (mut c Comp1) on_init() {
	c.a = 42
}

struct Comp2 {
mut:
	b int
}

fn (mut c Comp2) on_init() {
	c.b = 42
}

struct Comp3 {
mut:
	c int
}

fn (mut c Comp3) on_init() {
	c.c = 42
}

struct Container {
mut:
	id   string
	cmp1 Comp1
	cmp2 Comp2
	cmp3 Comp3
	cmp4 Comp1
	cmp5 Comp2
	cmp6 Comp3
	cmp7 Comp1
	cmp8 Comp2
	cmp9 Comp3
}

fn test_comptime_method_dispatch_on_struct_fields() {
	mut app := Container{}
	$for field in Container.fields {
		$if field.is_struct {
			$for method in field.methods {
				$if method.name == 'on_init' {
					app.$(field.name).on_init()
				}
			}
		}
	}
	assert app.cmp1.a == 42
	assert app.cmp2.b == 42
	assert app.cmp3.c == 42
	assert app.cmp4.a == 42
	assert app.cmp5.b == 42
	assert app.cmp6.c == 42
	assert app.cmp7.a == 42
	assert app.cmp8.b == 42
	assert app.cmp9.c == 42
}

struct ComptimeCallFieldHolder {
	cb fn () string = comptime_call_field_cb
}

fn comptime_call_field_cb() string {
	return 'cb'
}

fn test_comptime_for_method_name_selector_call() {
	f := Foo{}
	mut rets := []int{}
	$for m in Foo.methods {
		rets << f.$(m.name)()
		rets << f.$method()
	}
	assert rets == [1, 1, 2, 2]

	holder := ComptimeCallFieldHolder{}
	mut nested := []string{}
	$for field in ComptimeCallFieldHolder.fields {
		$for m in Foo.methods {
			$if field.typ is fn () string {
				nested << holder.$(field.name)()
			}
			nested << f.$(m.name)().str()
		}
	}
	assert nested == ['cb', '1', 'cb', '2']

	mut reverse_nested := []string{}
	$for m in Foo.methods {
		$for field in ComptimeCallFieldHolder.fields {
			reverse_nested << f.$(m.name)().str()
			$if field.typ is fn () string {
				reverse_nested << holder.$(field.name)()
			}
		}
	}
	assert reverse_nested == ['1', 'cb', '2', 'cb']
}

fn test_checker_fixture_rejects_forwarded_mut_value_for_pointer_storage() {
	fixture := 'vlib/v/checker/tests/modules/comptime_forwarded_mut_pointer_storage'
	mut args := ['-no-retry-compilation', '-nocolor', '-nocache', '-no-builtin', '-check',
		'-checker-fixture', '-b', 'c', '-prod']
	$if linux {
		job := os.getenv('GITHUB_JOB')
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if job == 'sanitize-memory-clang' || asan_glibc {
			// This host probe uses the Ubuntu shard's glibc.
			args << '-glibc'
		}
	}
	args << fixture
	mut process := os.new_process(@VEXE)
	process.set_work_folder(@VEXEROOT)
	process.set_args(args)
	process.set_redirect_stdio_merged()
	process.run()
	mut output := process.stdout_slurp()
	$if windows {
		output = fixturetest.slash_diagnostic_paths(output)
	}
	process.wait()
	exit_code := process.code
	process.close()
	expected := os.read_file(os.join_path(@VEXEROOT, fixture + '.out'))!
	assert exit_code == 1, output
	assert output == expected, output
}
