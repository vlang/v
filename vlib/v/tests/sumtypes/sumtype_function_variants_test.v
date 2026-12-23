type FunString17799 = FnAlias17799 | string

type FnAlias17799 = fn () string

fn foo_bar_17799(foo FnAlias17799) string {
	return foo()
}

fn test_sumtype_alias_fntype_smartcast() {
	fs := FunString17799(FnAlias17799(fn () string {
		return 'bar'
	}))
	assert foo_bar_17799(fs as FnAlias17799) == 'bar'
	if fs is FnAlias17799 {
		assert foo_bar_17799(fs) == 'bar'
		return
	}
	assert false
}

type RecursiveFunctionSum = fn([]RecursiveFunctionSum) RecursiveFunctionSum | int

fn recursive_function_sum_count(values []RecursiveFunctionSum) RecursiveFunctionSum {
	return values.len
}

fn test_recursive_function_variant_stores_projects_and_calls() {
	value := RecursiveFunctionSum(recursive_function_sum_count)
	copy := value
	callback := copy as fn ([]RecursiveFunctionSum) RecursiveFunctionSum
	result := callback([RecursiveFunctionSum(3), RecursiveFunctionSum(4)])
	assert result is int
	assert (result as int) == 2

	if value is fn ([]RecursiveFunctionSum) RecursiveFunctionSum {
		empty := value([]RecursiveFunctionSum{})
		assert empty is int
		assert (empty as int) == 0
	} else {
		assert false
	}
}

type Expr = Fun | int

struct Fun {
	f fn (int) int @[required]
}

fn test_sumtype_with_struct_fn_field_call() {
	f := Expr(0)
	if f is Fun {
		println((f as Fun).f(0))
	}
	assert true
}
