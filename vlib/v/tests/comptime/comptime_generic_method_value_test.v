struct GenericMethodHolder[T] {
	value T
}

fn (h GenericMethodHolder[T]) names[U](_ U) string {
	return '${T.name},${U.name}'
}

struct GenericCallbackHolder[T] {
	value T
}

fn (h GenericCallbackHolder[T]) with_arg[U](arg U) string {
	return '${h.value}${arg}'
}

fn (h GenericCallbackHolder[T]) is_big[U](arg U) bool {
	return arg > 1
}

@[heap; minify]
struct ComptimeFieldsOwner {
	a int
	b string
}

fn (o ComptimeFieldsOwner) takes_params(_left int, _right string) {}

enum ComptimeEnum {
	red
	green
}

type ComptimeSum = int | string

fn test_generic_method_value_in_comptime_fields_loop() {
	h := GenericMethodHolder[string]{'q'}
	mut names := []string{}
	$for field in ComptimeFieldsOwner.fields {
		f := h.names[int]
		names << '${field.name} ${f(1)}'
	}
	assert names == ['a string,int', 'b string,int']
}

fn test_generic_method_value_in_comptime_methods_loop() {
	h := GenericMethodHolder[string]{'q'}
	mut names := []string{}
	$for method in GenericMethodHolder[string].methods {
		f := h.names[int]
		names << '${method.name} ${f(1)}'
	}
	assert names == ['names string,int']
}

fn test_generic_method_value_as_array_callback_in_comptime_loop() {
	h := GenericCallbackHolder[string]{'q'}
	mut runs := 0
	$for field in ComptimeFieldsOwner.fields {
		assert [1, 2].map(h.with_arg[int]) == ['q1', 'q2'], field.name
		assert ['x'].map(h.with_arg[string]) == ['qx']
		assert [1, 2].any(h.is_big[int])
		assert ![0, 1].any(h.is_big[int])
		assert [2, 3].all(h.is_big[int])
		assert ![1, 2].all(h.is_big[int])
		assert [1, 2, 3].filter(h.is_big[int]) == [2, 3]
		assert [1, 2, 3].count(h.is_big[int]) == 2
		assert [1, 2, 3].filter(h.is_big[int]).map(h.with_arg[int]) == ['q2', 'q3']
		runs++
	}
	assert runs == 2
}

fn test_generic_method_value_in_comptime_values_loop() {
	h := GenericCallbackHolder[string]{'q'}
	mut names := []string{}
	$for item in ComptimeEnum.values {
		f := h.with_arg[int]
		names << '${item.name} ${f(1)} ${[2].map(h.with_arg[int])}'
	}
	assert names == ["red q1 ['q2']", "green q1 ['q2']"]
}

fn test_generic_method_value_in_comptime_variants_loop() {
	h := GenericCallbackHolder[string]{'q'}
	mut names := []string{}
	$for variant in ComptimeSum.variants {
		f := h.with_arg[int]
		names << '${typeof(variant.typ).name} ${f(1)} ${[2].map(h.with_arg[int])}'
	}
	assert names == ["int q1 ['q2']", "string q1 ['q2']"]
}

fn test_generic_method_value_in_comptime_attributes_loop() {
	h := GenericCallbackHolder[string]{'q'}
	mut names := []string{}
	$for attr in ComptimeFieldsOwner.attributes {
		f := h.with_arg[int]
		names << '${attr.name} ${f(1)} ${[2].map(h.with_arg[int])}'
	}
	assert names == ["heap q1 ['q2']", "minify q1 ['q2']"]
}

fn test_generic_method_value_in_comptime_params_loop() {
	h := GenericCallbackHolder[string]{'q'}
	mut names := []string{}
	$for method in ComptimeFieldsOwner.methods {
		$for param in method.params {
			f := h.with_arg[int]
			names << '${method.name} ${param.name} ${f(1)} ${[2].map(h.with_arg[int])}'
		}
	}
	assert names == ["takes_params _left q1 ['q2']", "takes_params _right q1 ['q2']"]
}

fn test_generic_method_value_in_nested_comptime_loops() {
	h := GenericCallbackHolder[string]{'q'}
	mut names := []string{}
	$for field in ComptimeFieldsOwner.fields {
		$for item in ComptimeEnum.values {
			f := h.with_arg[int]
			names << '${field.name} ${item.name} ${f(1)} ${[2].map(h.with_arg[int])}'
		}
	}
	assert names == ["a red q1 ['q2']", "a green q1 ['q2']", "b red q1 ['q2']", "b green q1 ['q2']"]
}
