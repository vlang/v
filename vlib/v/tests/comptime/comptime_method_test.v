struct Test {}

struct Test2 {}

fn (t Test) t_0() ?int {
	return none
}

fn (t Test) t_1() int {
	return 0
}

fn (t Test) t_2() bool {
	return true
}

fn (t Test) t_3() Test {
	return t
}

fn test_comptime_method_return_types() {
	t := Test{}
	assert t_bool(t, 't_2')? == true
	assert t_int(t, 't_1')? == 0
	t_struct(t, 't_3')
}

fn t_bool[T](val T, method_name string) ?bool {
	$for f in T.methods {
		if method_name == f.name {
			$if f.return_type is bool {
				return val.$method()
			}
			$if f.return_type is int {
				val.$method()
			}
		}
	}
	return none
}

fn t_int[T](val T, method_name string) ?int {
	$for f in T.methods {
		if method_name == f.name {
			$if f.return_type is bool {
				val.$method()
			}
			$if f.return_type is int {
				return val.$method()
			}
		}
	}
	return none
}

fn t_struct[T](val T, method_name string) {
	mut s := map[string]string{}

	$for f in T.methods {
		$if f.return_type is Test2 {
			b := s[f.name] or {
				println('z')
				''
			}
			dump(b)
		}
		$if f.return_type is Test {
			c := val.$method() or { Test{} }
			dump(c)

			s[f.name] = f.name
			dump(s)
			assert f.name == 't_3'
			assert s[f.name] == 't_3'

			b := s[f.name] or {
				println('z')
				''
			}
			dump(b)
			return
		}
	}
	assert false
}

struct TestStruct {
mut:
	one_arg_called    bool
	two_args_called   bool
	three_args_called bool
}

fn (mut t TestStruct) one_arg(a1 string) {
	t.one_arg_called = true
}

fn (mut t TestStruct) two_args(a2 string, b2 int) {
	t.two_args_called = true
}

fn (mut t TestStruct) three_args(a3 string, b3 int, c3 []string) {
	t.three_args_called = true
}

fn test_comptime_method_names() {
	mut num_methods := 0
	$for method in TestStruct.methods {
		if method.name == 'one_arg' {
			assert method.args[0].name == 'a1'
			num_methods++
		} else if method.name == 'two_args' {
			assert method.args[0].name == 'a2'
			assert method.args[1].name == 'b2'
			num_methods++
		} else if method.name == 'three_args' {
			assert method.args[0].name == 'a3'
			assert method.args[1].name == 'b3'
			assert method.args[2].name == 'c3'
			num_methods++
		}
	}
	assert num_methods == 3
}

fn test_comptime_call_method() {
	mut t := TestStruct{}
	$for method in TestStruct.methods {
		if method.name == 'one_arg' {
			t.$method('one')
		} else if method.name == 'two_args' {
			t.$method('two', 2)
		} else if method.name == 'three_args' {
			t.$method('three', 3, ['th', 'ree'])
		}
	}
	assert t.one_arg_called
	assert t.two_args_called
	assert t.three_args_called
}

struct App {}

fn (mut app App) method_one() string {
	return '1'
}

fn (mut app App) method_two() string {
	return '2'
}

fn reflect_call(method_name string) string {
	a := App{}
	$for method in App.methods {
		if method.name == method_name {
			return a.$method() + ''
		}
	}
	panic('Method not supported: ${method_name}')
}

fn test_comptime_method_call() {
	result := reflect_call('method_one')
	println(result)
	assert result == '1'
}

struct CheckedArgsReceiver {}

fn (t CheckedArgsReceiver) one_arg(a string) string {
	println(a)
	return a
}

fn (t CheckedArgsReceiver) two_args(a string, b int) string {
	println('${a}:${b}')
	return a
}

fn test_comptime_method_call_checks_name() {
	t := CheckedArgsReceiver{}
	mut out := ''
	$for method in CheckedArgsReceiver.methods {
		$if method.name == 'one_arg' {
			res := t.$method(method.name)
			out += res
		} $else $if method.name == 'two_args' {
			res := t.$method(method.name, 42)
			out += res
		}
	}
	assert out == 'one_argtwo_args'
}

struct Base {
mut:
	n int
}

struct Ctx {
	Base
	tag string
}

struct EmbeddedContextApp {}

fn (mut app EmbeddedContextApp) bump(mut b Base) {
	b.n += 2
}

fn dispatch[A, X](mut app A, mut ctx X) {
	$for method in A.methods {
		app.$method(mut ctx)
	}
}

// A reflected call passes the embedded struct of its first argument when the
// method expects that struct (as veb does with a custom Context that embeds
// veb.Context), so the checker must accept the embedding type there.
fn test_reflected_call_passes_embedded_struct_to_mut_param() {
	mut app := EmbeddedContextApp{}
	mut ctx := Ctx{
		tag: 'x'
	}
	dispatch(mut app, mut ctx)
	assert ctx.n == 2
	assert ctx.tag == 'x'
}

struct Context {
mut:
	value int
}

struct MutableContextApp {}

fn (_ MutableContextApp) by_ref(mut ctx &Context) {
	ctx.value += 10
}

fn (_ MutableContextApp) by_value(mut ctx Context) {
	ctx.value++
}

fn call_methods(app MutableContextApp, mut user_context Context) {
	$for method in MutableContextApp.methods {
		if method.name == 'by_ref' {
			mut p := &user_context
			app.$method(mut p)
		} else if method.name == 'by_value' {
			app.$method(mut user_context)
		}
	}
}

fn test_comptime_method_call_mut_ref_param() {
	app := MutableContextApp{}
	mut ctx := Context{}
	call_methods(app, mut ctx)
	assert ctx.value == 11
}

fn call_methods_generic[A](app A, mut user_context Context) {
	$for method in A.methods {
		if method.name == 'by_ref' {
			mut p := &user_context
			app.$method(mut p)
		} else if method.name == 'by_value' {
			app.$method(mut user_context)
		}
	}
}

fn test_comptime_method_call_mut_ref_param_generic() {
	mut ctx := Context{}
	call_methods_generic(MutableContextApp{}, mut ctx)
	assert ctx.value == 11
}

fn call_by_value_with_local_and_ref(app MutableContextApp) int {
	mut local := Context{}
	mut p := &local
	$for method in MutableContextApp.methods {
		if method.name == 'by_value' {
			app.$method(mut local)
			app.$method(mut p)
		}
	}
	return local.value
}

fn test_comptime_method_call_mut_value_param_with_local_and_ref() {
	assert call_by_value_with_local_and_ref(MutableContextApp{}) == 2
}

fn forward_generic_methods[A](app A, mut ctx Context) {
	call_methods_generic[A](app, mut ctx)
}

fn forward_generic_methods_container[A](apps A, mut ctx Context) {
	forward_generic_methods(apps[0], mut ctx)
}

fn forward_generic_methods_deep[A](app A, mut ctx Context) {
	forward_generic_methods_container[[]A]([app], mut ctx)
}

fn forward_generic_methods_cycle[A](app A, mut ctx Context, depth int) {
	if depth > 0 {
		forward_generic_methods_cycle[A](app, mut ctx, depth - 1)
	} else {
		forward_generic_methods_deep[A](app, mut ctx)
	}
}

fn test_comptime_method_call_mut_ref_param_forwarded() {
	mut ctx := Context{}
	forward_generic_methods(MutableContextApp{}, mut ctx)
	assert ctx.value == 11
	forward_generic_methods_deep(MutableContextApp{}, mut ctx)
	assert ctx.value == 22
	forward_generic_methods_cycle(MutableContextApp{}, mut ctx, 3)
	assert ctx.value == 33
}

fn (app MutableContextApp) forward_methods[X](mut ctx Context) {
	call_methods_generic[MutableContextApp](app, mut ctx)
}

fn forward_generic_receiver_methods[A](app A, mut ctx Context) {
	app.forward_methods[int](mut ctx)
}

fn test_comptime_method_call_mut_ref_param_generic_method_forwarded() {
	mut ctx := Context{}
	forward_generic_receiver_methods(MutableContextApp{}, mut ctx)
	assert ctx.value == 11
}

struct OtherApp {}

fn (_ OtherApp) forward_methods[X](mut ctx Context) {
	ctx.value += 7
}

fn test_comptime_method_call_forwarding_uses_each_concrete_receiver() {
	mut ctx := Context{}
	forward_generic_receiver_methods(OtherApp{}, mut ctx)
	assert ctx.value == 7
	forward_generic_receiver_methods(MutableContextApp{}, mut ctx)
	assert ctx.value == 18
}

struct Struct1 {
	num f64
}

pub type DoThingFunc = fn (f32) bool

fn (mut s Struct1) do_thing(a f32) bool {
	return false
}

fn register[T]() {
	obj := T{}
	mut called := false
	$for method in T.methods {
		$if method !is DoThingFunc {
			println('method ${method.name} is not do thing')
			assert false
		} $else {
			println('method ${method.name} is do thing')
			assert obj.$method(1.23) == false
			called = true
		}
	}
	assert called
}

fn test_comptime_method_signature_check() {
	register[Struct1]()
}

struct IntMethodApp {}

fn (mut app IntMethodApp) method_one() int {
	return 1
}

fn (mut app IntMethodApp) method_two() int {
	return 2
}

fn reflect_int_call(method_name string) int {
	a := IntMethodApp{}
	$for method in IntMethodApp.methods {
		if method.name == method_name {
			return a.$method()
		}
	}
	panic('Method not supported: ${method_name}')
}

fn test_comptime_call_type() {
	result := reflect_int_call('method_one')
	assert result == 1
}

fn test_method_metadata_str() {
	mut count := 0
	$for method in Test.methods {
		assert method.str().contains(method.name)
		count++
	}
	assert count > 0
}
