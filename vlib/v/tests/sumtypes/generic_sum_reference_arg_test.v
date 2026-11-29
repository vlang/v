// Regression test for https://github.com/vlang/v/issues/33103: the result of a
// generic function returning `&T` (T a sum type) passed straight to a `&T`
// parameter must be passed as is, not as the address of a temporary.
type GenericSumRefExpr = int | string

struct GenericSumRefWrapper {
	expr &GenericSumRefExpr
}

fn generic_sum_ref_heap_copy[T](v T) &T {
	mut p := unsafe { &T(voidptr(malloc(int(sizeof(T))))) }
	unsafe {
		*p = v
	}
	return p
}

fn generic_sum_ref_wrap(expr &GenericSumRefExpr) GenericSumRefWrapper {
	return GenericSumRefWrapper{expr}
}

fn generic_sum_ref_is(expr &GenericSumRefExpr, want string) bool {
	return *expr == GenericSumRefExpr(want)
}

fn test_generic_call_returning_sum_reference_passed_directly() {
	direct := generic_sum_ref_wrap(generic_sum_ref_heap_copy(GenericSumRefExpr('hello')))
	assert *direct.expr == GenericSumRefExpr('hello')
	assert generic_sum_ref_is(generic_sum_ref_heap_copy(GenericSumRefExpr('world')), 'world')
	num := generic_sum_ref_wrap(generic_sum_ref_heap_copy(GenericSumRefExpr(42)))
	assert *num.expr == GenericSumRefExpr(42)
}

fn test_generic_call_returning_sum_reference_via_local() {
	ref := generic_sum_ref_heap_copy(GenericSumRefExpr('hello'))
	via_local := generic_sum_ref_wrap(ref)
	assert *via_local.expr == GenericSumRefExpr('hello')
}

fn generic_sum_ref_identity[T](v T) T {
	return v
}

fn test_generic_call_returning_sum_value_passed_to_reference() {
	by_value := generic_sum_ref_wrap(generic_sum_ref_identity(GenericSumRefExpr('value')))
	assert *by_value.expr == GenericSumRefExpr('value')
	assert generic_sum_ref_is(generic_sum_ref_identity(GenericSumRefExpr('other')), 'other')
}

fn test_explicitly_specialized_generic_call_returning_sum_reference() {
	explicit := generic_sum_ref_wrap(generic_sum_ref_heap_copy[GenericSumRefExpr](GenericSumRefExpr('explicit')))
	assert *explicit.expr == GenericSumRefExpr('explicit')
	assert generic_sum_ref_is(generic_sum_ref_heap_copy[GenericSumRefExpr]('typed'), 'typed')
}
