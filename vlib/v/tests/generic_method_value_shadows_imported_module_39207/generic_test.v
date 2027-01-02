module main

struct Plain {
	value int
}

fn (p Plain) names[U](u U) string {
	return 'plain ${p.value} ${u}'
}

fn Plain.make[U](u U) string {
	return 'static ${u}'
}

fn of_param[T](shapes Wrapped[T], x T) string {
	f := shapes.names[T]
	return shapes.names[T](x) + '|' + f(x)
}

fn of_mut_param[T](mut shapes Wrapped[T], x T) string {
	f := shapes.names[T]
	return shapes.names[T](x) + '|' + f(x)
}

fn of_local[T](x T) string {
	shapes := Wrapped[T]{x}
	f := shapes.names[T]
	return shapes.names[T](x) + '|' + f(x)
}

fn of_plain_local[T](x T) string {
	shapes := Plain{1}
	f := shapes.names[T]
	return shapes.names[T](x) + '|' + f(x)
}

fn of_loop[T](x T) string {
	mut res := ''
	for shapes in [Wrapped[T]{x}] {
		f := shapes.names[T]
		res += shapes.names[T](x) + '|' + f(x)
	}
	return res
}

fn maybe[T](x T) ?Wrapped[T] {
	return Wrapped[T]{x}
}

fn of_if_guard[T](x T) string {
	if shapes := maybe(x) {
		f := shapes.names[T]
		return shapes.names[T](x) + '|' + f(x)
	}
	return ''
}

fn pair[T](x T) (int, Wrapped[T]) {
	return 1, Wrapped[T]{x}
}

fn of_multi_return[T](x T) string {
	_, shapes := pair(x)
	f := shapes.names[T]
	return shapes.names[T](x) + '|' + f(x)
}

fn of_capture[T](x T) string {
	shapes := Wrapped[T]{x}
	c := fn [shapes, x] [T]() string {
		f := shapes.names[T]
		return shapes.names[T](x) + '|' + f(x)
	}
	return c()
}

fn of_lambda[T](x T) string {
	return [Wrapped[T]{x}].map(|shapes| shapes.names[T](x))[0]
}

fn of_lambda_value[T](x T) string {
	return [Wrapped[T]{x}].map(|shapes| apply(shapes.names[T], x))[0]
}

fn of_select[T](x T) string {
	ch := chan Wrapped[T]{cap: 1}
	ch <- Wrapped[T]{x}
	select {
		shapes := <-ch {
			f := shapes.names[T]
			return shapes.names[T](x) + '|' + f(x)
		}
	}
	return ''
}

fn (shapes Wrapped[T]) of_receiver() string {
	f := shapes.names[int]
	return shapes.names[int](4) + '|' + f(4)
}

fn apply[T](f fn (T) string, x T) string {
	return f(x)
}

fn of_argument[T](x T) string {
	shapes := Wrapped[T]{x}
	return apply(shapes.names[T], x)
}

fn static_method_value[T](x T) string {
	f := Plain.make[T]
	return f(x)
}

fn test_a_local_value_of_a_generic_function_hides_a_module_imported_only_by_another_file() {
	both := 'method 5 5|method 5 5'
	assert of_param(Wrapped[int]{5}, 5) == both
	mut w := Wrapped[int]{5}
	assert of_mut_param(mut w, 5) == both
	assert of_local(5) == both
	assert of_local('a') == 'method a a|method a a'
	assert of_plain_local('a') == 'plain 1 a|plain 1 a'
	assert of_loop(5) == both
	assert of_if_guard(5) == both
	assert of_multi_return(5) == both
	assert of_capture(5) == both
	assert of_lambda(5) == 'method 5 5'
	assert of_lambda_value(5) == 'method 5 5'
	assert of_select(5) == both
	assert Wrapped[int]{1}.of_receiver() == 'method 1 4|method 1 4'
	assert of_argument('a') == 'method a a'
	assert other() == 7
}

fn test_a_static_generic_method_is_a_value_in_a_generic_function() {
	assert static_method_value(2) == 'static 2'
	assert static_method_value('a') == 'static a'
}
