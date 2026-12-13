// vtest ownership
// vtest vflags: -autofree -gc none

module main

fn replace_mut_array(mut values []u64, length int, value u64) {
	values = []u64{len: length, init: value}
}

fn borrow_array_first(values &[]u64) u64 {
	// Observe the borrowed array header without transferring its ownership.
	return unsafe { (*values)[0] }
}

fn test_mut_array_replacement_preserves_the_value_in_the_callers_slot() {
	mut values := []u64{len: 2, init: 1}
	for i in 0 .. 3 {
		replace_mut_array(mut values, i + 3, u64(i + 7))
		assert values.len == i + 3
		assert values[0] == u64(i + 7)
		assert borrow_array_first(&values) == u64(i + 7)
		values << u64(99)
		assert values.last() == 99
	}
}

fn replace_two_mut_arrays(mut left []u64, mut right []u64) {
	left, right = [u64(21)], [u64(34)]
}

fn test_mut_array_tuple_replacement_preserves_both_caller_values() {
	mut left := [u64(1)]
	mut right := [u64(2)]
	replace_two_mut_arrays(mut left, mut right)
	assert left == [u64(21)]
	assert right == [u64(34)]
	left << u64(55)
	right << u64(89)
	assert left.last() == 55
	assert right.last() == 89
}

fn replace_mut_array_before_return(mut values []u64) {
	values = [u64(13)]
	return
}

fn replace_mut_array_before_error(mut values []u64) ! {
	values = [u64(17)]
	return error('replacement installed')
}

fn test_mut_array_replacement_survives_early_return_and_error() {
	mut values := [u64(1)]
	replace_mut_array_before_return(mut values)
	assert values == [u64(13)]
	mut saw_error := false
	replace_mut_array_before_error(mut values) or {
		saw_error = true
		assert err.msg() == 'replacement installed'
		assert values == [u64(17)]
	}
	assert saw_error
	values << u64(99)
	assert values.last() == 99
}

struct SumCopyAgg {
	name string
}

struct SumCopyLit {
	text string
}

type SumCopyPrim = &SumCopyAgg | SumCopyLit

struct SumCopyNum {
	op   string
	prim SumCopyPrim
}

struct SumCopyNeg {
	inner string
}

type SumCopyExpr = SumCopyNeg | SumCopyNum

struct SumCopyDerived {
	expr SumCopyExpr
}

fn sum_copy_operation_buffer(value &SumCopyExpr) voidptr {
	if value is SumCopyNum {
		return voidptr(value.op.str)
	}
	panic('expected numeric expression')
}

fn sum_copy_payload_buffer(value &SumCopyExpr) voidptr {
	if value is SumCopyNum {
		if value.prim is SumCopyLit {
			return voidptr(value.prim.text.str)
		}
		if value.prim is &SumCopyAgg {
			return voidptr(value.prim.name.str)
		}
	}
	panic('expected numeric payload')
}

fn sum_copy_pointer(value &SumCopyExpr) &SumCopyAgg {
	if value is SumCopyNum {
		if value.prim is &SumCopyAgg {
			return value.prim
		}
	}
	panic('expected pointer payload')
}

fn assert_sum_copy_value(value &SumCopyExpr, n int) {
	assert value is SumCopyNum
	if value is SumCopyNum {
		assert value.op == 'op'.repeat(n)
		if value.prim is SumCopyLit {
			assert value.prim.text == 'lit'.repeat(n)
		} else if value.prim is &SumCopyAgg {
			assert value.prim.name == 'box'.repeat(n)
		} else {
			assert false
		}
	}
}

fn replace_mut_array_with_indexed_sum_fields(mut values []SumCopyExpr, borrowed &SumCopyAgg, n int) {
	values = []SumCopyExpr{cap: 3}
	sources := [
		SumCopyDerived{
			expr: SumCopyExpr(SumCopyNum{'op'.repeat(n), SumCopyPrim(SumCopyLit{'lit'.repeat(n)})})
		},
		SumCopyDerived{
			expr: SumCopyExpr(SumCopyNum{'op'.repeat(n), SumCopyPrim(&SumCopyAgg{'box'.repeat(n)})})
		},
		SumCopyDerived{
			expr: SumCopyExpr(SumCopyNum{'op'.repeat(n), SumCopyPrim(borrowed)})
		},
	]
	for i in 0 .. sources.len {
		values << sources[i].expr
		// Check independence while both owners are live, before either cleanup runs.
		assert sum_copy_operation_buffer(unsafe { &values[i] }) != sum_copy_operation_buffer(&sources[i].expr)
		assert_sum_copy_value(&sources[i].expr, n)
	}
	assert sum_copy_payload_buffer(unsafe { &values[0] }) != sum_copy_payload_buffer(&sources[0].expr)
	assert voidptr(sum_copy_pointer(unsafe { &values[1] })) != voidptr(sum_copy_pointer(&sources[1].expr))
	assert sum_copy_payload_buffer(unsafe { &values[1] }) != sum_copy_payload_buffer(&sources[1].expr)
	assert voidptr(sum_copy_pointer(unsafe { &values[2] })) == voidptr(borrowed)
	assert sum_copy_payload_buffer(unsafe { &values[2] }) == voidptr(borrowed.name.str)
}

fn test_mut_array_replacement_retains_copied_nested_sum_fields() {
	mut values := []SumCopyExpr{}
	for n in 1 .. 4 {
		borrowed := SumCopyAgg{'box'.repeat(n)}
		replace_mut_array_with_indexed_sum_fields(mut values, &borrowed, n)
		assert values.len == 3
		for i in 0 .. values.len {
			assert_sum_copy_value(unsafe { &values[i] }, n)
		}
		assert voidptr(sum_copy_pointer(unsafe { &values[2] })) == voidptr(&borrowed)
		// Release this iteration's copies before their borrowed pointee leaves scope.
		values = []SumCopyExpr{}
		assert borrowed.name == 'box'.repeat(n)
	}
}

struct SumCopyCalls {
mut:
	count int
}

fn sum_copy_index(mut calls SumCopyCalls) int {
	calls.count++
	return 0
}

fn test_indexed_sum_fields_copy_into_map_arrays_and_struct_fields_once() {
	sources := [
		SumCopyDerived{
			expr: SumCopyExpr(SumCopyNum{'op'.repeat(2), SumCopyPrim(SumCopyLit{'lit'.repeat(2)})})
		},
	]
	{
		mut calls := SumCopyCalls{}
		mut groups := map[string][]SumCopyExpr{}
		groups['values'] << sources[sum_copy_index(mut calls)].expr
		assert calls.count == 1
		assert sum_copy_payload_buffer(unsafe { &groups['values'][0] }) != sum_copy_payload_buffer(&sources[0].expr)
		holder := SumCopyDerived{
			expr: sources[sum_copy_index(mut calls)].expr
		}
		assert calls.count == 2
		assert sum_copy_payload_buffer(&holder.expr) != sum_copy_payload_buffer(&sources[0].expr)
		assert_sum_copy_value(&holder.expr, 2)
		assert_sum_copy_value(unsafe { &groups['values'][0] }, 2)
	}
	// The copied destinations can be destroyed before their still-readable source.
	assert_sum_copy_value(&sources[0].expr, 2)
}

type SumCopyAggPointer = &SumCopyAgg

type SumCopyAliasPrim = SumCopyAggPointer | SumCopyLit

struct SumCopyAliasNum {
	prim SumCopyAliasPrim
}

type SumCopyAliasExpr = SumCopyAliasNum | bool

struct SumCopyAliasDerived {
	expr SumCopyAliasExpr
}

fn sum_copy_alias_pointer(value &SumCopyAliasExpr) SumCopyAggPointer {
	if value is SumCopyAliasNum {
		if value.prim is SumCopyAggPointer {
			return value.prim
		}
	}
	panic('expected aliased pointer payload')
}

fn test_indexed_sum_owned_pointer_alias_copy_can_end_before_source() {
	sources := [
		SumCopyAliasDerived{
			expr: SumCopyAliasExpr(SumCopyAliasNum{
				prim: SumCopyAliasPrim(SumCopyAggPointer(&SumCopyAgg{'box'.repeat(2)}))
			})
		},
	]
	{
		mut values := []SumCopyAliasExpr{}
		values << sources[0].expr
		original := sum_copy_alias_pointer(&sources[0].expr)
		copied := sum_copy_alias_pointer(unsafe { &values[0] })
		assert voidptr(copied) != voidptr(original)
		assert voidptr(copied.name.str) != voidptr(original.name.str)
		assert copied.name == 'box'.repeat(2)
	}
	assert sum_copy_alias_pointer(&sources[0].expr).name == 'box'.repeat(2)
}
