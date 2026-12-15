import math

fn apply_f64(value f64, f fn (f64) f64) f64 {
	return f(value)
}

fn test_generic_fn_value_is_inferred_from_expected_fn_type() {
	assert apply_f64(-1.25, math.abs) == 1.25
}

struct GenericFnArgFoo {}

fn generic_fn_arg_handler[T](x T) int {
	_ := x
	return 41
}

fn generic_fn_arg_run[T](h fn (T) int) int {
	return h(T{}) + 1
}

fn test_generic_fn_value_is_monomorphized_from_generic_call_arg() {
	assert generic_fn_arg_run[GenericFnArgFoo](generic_fn_arg_handler) == 42
}

struct GenericFnArgRunner {}

fn (r GenericFnArgRunner) run[T](h fn (T) int) int {
	_ := r
	return h(T{}) + 1
}

fn test_generic_fn_value_is_monomorphized_from_generic_method_call_arg() {
	assert GenericFnArgRunner{}.run[GenericFnArgFoo](generic_fn_arg_handler) == 42
}

fn generic_fn_arg_named_handler[U](x U) int {
	_ := x
	return 41
}

fn (r GenericFnArgRunner) run_inferred[T](x T, h fn (T) int) int {
	_ := r
	return h(x) + 1
}

fn test_generic_fn_value_is_monomorphized_from_inferred_generic_method_call_arg() {
	assert GenericFnArgRunner{}.run_inferred(GenericFnArgFoo{}, generic_fn_arg_named_handler) == 42
}

fn (r GenericFnArgRunner) run_variadic[T](handlers ...fn (T) int) int {
	_ := r
	return handlers[0](T{}) + 1
}

fn test_generic_fn_value_is_monomorphized_from_variadic_generic_method_call_arg() {
	assert GenericFnArgRunner{}.run_variadic[GenericFnArgFoo](generic_fn_arg_named_handler) == 42
}

fn (r GenericFnArgRunner) run_variadic_inferred[T](x T, handlers ...fn (T) int) int {
	_ := r
	return handlers[0](x) + 1
}

fn test_generic_fn_value_is_monomorphized_from_inferred_variadic_generic_method_call_arg() {
	assert GenericFnArgRunner{}.run_variadic_inferred(GenericFnArgFoo{},
		generic_fn_arg_named_handler) == 42
}

fn test_generic_fn_infer_fn_type_argument() {
	to_r := fn (x int) rune {
		return [`😺`, `😸`, `😹`, `😻`, `😾`][x - 1]
	}
	to_f64 := fn (x int) f64 {
		return f64(x) + 0.123
	}
	to_s := fn (x int) string {
		return ['One', 'Two', 'Three', 'Four', 'Five'][x - 1]
	}

	items := [1, 2, 3, 4, 5]

	ret_r := fmap(to_r, items)
	println('${ret_r.map(rune(it))}')
	assert '${ret_r.map(rune(it))}' == '[`😺`, `😸`, `😹`, `😻`, `😾`]'

	// returns random same number for every item in array
	ret_f64 := fmap(to_f64, items)
	println(ret_f64)
	assert ret_f64 == [1.123, 2.123, 3.123, 4.123, 5.123]

	ret_s := fmap(to_s, items)
	println(ret_s)
	assert ret_s == ['One', 'Two', 'Three', 'Four', 'Five']
}

// [noah04 #14214] code
fn fmap[I, O](func fn (I) O, list []I) []O {
	return []O{len: list.len, init: func(list[index])}
}

fn test_generic_fn_infer_fn_type_using_ref_arg() {
	ret := call_generic_fn(fn (a &int) bool {
		return *a > 0
	}, 1)
	assert ret
}

fn call_generic_fn[T](cb fn (&T) bool, input T) bool {
	dump(cb(&input))
	ret := cb(&input)
	return ret
}
