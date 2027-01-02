module main

import bindings
import errors
import items
import kinds
import second.part
import settings as conf
import store
import via

struct Mine {
	store.Limits
	options store.Options
}

// Issue #38920: a default reads the constants of its own module, whatever the file that
// creates the struct imports.
fn test_default_reads_constant_named_like_import() {
	b := store.Box{}
	assert b.count == 3
	assert b.size == 7
	assert b.double == 14
	assert b.copy == [1, 2, 3]
	assert b.text == '3 7'
	assert b.fixed == [3, 7]!
	assert b.max == 10
	assert b.limits.max == 3
	assert items.len == 100
	assert conf.level == 500
	assert conf.double() == 700
}

// Issue #39104: the call of a method of the constant called the function `first` of the module.
fn test_default_calls_method_of_constant_named_like_import() {
	assert store.Box{}.first == 1
	assert store.first_item() == 1
	assert items.first() == 300
}

fn test_default_reads_constant_named_like_local() {
	names := ['x']
	top := 1
	assert store.Box{}.named == 11
	assert names.len == top
}

fn test_default_of_params_embedded_and_nested_struct() {
	assert store.describe() == '3 7'
	assert store.describe(size: 1) == '3 1'
	mine := Mine{}
	assert mine.max == 10
	assert mine.options.count == 3
	boxes := []store.Box{len: 1}
	assert boxes[0].count == 3
}

fn test_default_used_in_another_file_of_its_module() {
	assert store.read() == '5 500'
}

fn test_default_reads_import_of_its_own_file() {
	b := store.Imported{}
	assert b.size == 1
	assert int(b.kind) == 1
	assert b.name == 'first'
	assert part.size == 2
	assert int(part.Kind.large) == 2
	assert part.name() == 'second'
}

fn check_unbound(u bindings.Unbound) {
	assert u.error == 7
	assert u.or_source == 14
	assert u.or_option == 7
	assert u.method == 11
	assert u.module_fn == 40
	assert u.array_arg == [3, 1, 2, 3, 1, 2]
	assert u.user_sort == 61
	assert u.user_map == 91
	assert u.fn_field == 60
	assert u.array_len == [1, 1]
	assert u.map_it == [13, 11, 12]
	assert u.sort_it
	assert u.lambda == [33, 31, 32]
	assert u.declaration == 5
	assert u.loop == 34
}

fn check_bound(b bindings.Bound) {
	assert b.mapped == [8, 6, 7]
	assert b.filtered == [3]
	assert b.counted == 3
	assert !b.any
	assert b.all
	assert b.sorted == [3, 2, 1]
	assert b.array == [4, 6, 8, 10, 12]
	assert b.message == 9
	assert b.lambda == [8, 6, 7]
	assert b.compared == [3, 2, 1]
	assert b.in_array == [[1, 2], [1, 2], [1, 2]]
	assert b.in_init == [[3, 2, 1], [3, 2, 1]]
	assert b.in_or == [12, 10, 11]
	assert b.in_sort == [13, 12, 11]
	assert b.in_args == [27, 23, 25]
}

fn check_guarded(g bindings.Guarded) {
	assert g.order == [3, 2, 1]
	assert g.failed == 8
	assert g.chained == 9
	assert g.absent == 7
}

fn refuse() !int {
	return error('failed')
}

// The names `err`, `it`, `a`, `b` and `index` are variables in some places. Everywhere else in
// a default they are constants of its module, also where the caller has such a variable.
fn test_default_reads_names_that_v_binds_elsewhere() {
	check_unbound(bindings.Unbound{})
	check_bound(bindings.Bound{})
	check_guarded(bindings.Guarded{})
}

fn test_default_ignores_locals_with_names_that_v_binds() {
	a, b, it, index, err := 1000, 2000, 3000, 4000, 5000
	size, x, n, tool, nums := 6000, 7000, 8000, 9000, [1]
	check_unbound(bindings.Unbound{})
	check_bound(bindings.Bound{})
	check_guarded(bindings.Guarded{})
	assert a + b + it + index + err == 15000
	assert size + x + n + tool + nums[0] == 30001
}

fn test_default_ignores_names_that_v_binds_around_the_struct() {
	refuse() or {
		check_unbound(bindings.Unbound{})
		check_bound(bindings.Bound{})
		check_guarded(bindings.Guarded{})
		assert err.msg() == 'failed'
	}
	assert [1].map(bindings.Unbound{}.user_map + it) == [92]
	assert []int{len: 2, init: bindings.Unbound{}.array_len.len + index} == [2, 3]
}

fn check_error_in_lambdas(l errors.Lambdas) {
	assert l.in_result == 'ax bx'
	assert l.in_option == 'aconst bconst'
	assert l.in_guard == 'ax bx'
	assert l.in_guard_then == 'avconst bvconst'
	assert l.option_guard == 'aconst bconst'
	assert l.nested == 'aaxabx baxbbx'
	assert l.parameter == 'a! b!'
	assert l.parameter_or == 'a! b!'
	assert l.or_in_lambda == 'aconst bconst'
	assert l.or_in_or == 'ax. bx.'
	assert l.option_in_or == 'ax bx'
	assert l.outside == 'aconst bconst'
	assert l.after == 'xaconst bconst'
}

// A lambda sees the `err` of the block around it, and the constant `err` outside of one.
fn test_default_reads_err_in_lambda() {
	check_error_in_lambdas(errors.Lambdas{})
	err := 'local'
	check_error_in_lambdas(errors.Lambdas{})
	assert err == 'local'
}

fn test_default_reads_err_in_lambda_around_the_struct() {
	refuse() or {
		check_error_in_lambdas(errors.Lambdas{})
		assert err.msg() == 'failed'
	}
}

struct DepsLocal {
	size  int
	level int
	items []int
}

// Issue #39219: a default that reads an import of its own file keeps reading that import,
// also where the caller has a variable with the name of the import.
fn test_default_import_selector_not_shadowed_by_caller_local() {
	deps := DepsLocal{
		size:  77
		level: 78
		items: [9, 8]
	}
	v := via.Via{}
	assert v.const_sel == 3
	assert v.call_arg == 6
	assert v.fn_call == 6
	assert v.fn_ret == 4
	assert int(v.enum_val) == 1
	assert v.conf_level == 9
	assert v.items_len == 3
	assert v.items_first == 5
	assert deps.size == 77
	assert deps.level == 78
	assert deps.items.len == 2
}

fn test_default_import_selector_not_shadowed_by_loop_or_lambda_name() {
	mut sum := 0
	for deps in [DepsLocal{
		size:  1
		level: 2
		items: [3]
	}] {
		v := via.Via{}
		sum += v.const_sel + v.conf_level + deps.size
	}
	assert sum == 13
	mapped := [DepsLocal{
		size:  4
		level: 5
		items: [6]
	}].map(|deps| via.Via{}.const_sel + deps.size)
	assert mapped == [7]
}

fn check_generic_kinds(g kinds.Generic[int]) {
	assert int(g.kind) == 1
	assert int(g.alias) == 1
	assert int(g.nested) == 1
	assert int(g.renamed) == 2
	assert g.number == 11
	assert g.text == 'large'
	assert !g.same
	assert g.list.map(int(it)) == [1, 0]
	assert int(g.picked) == 1
	assert int(g.pick) == 2
}

fn check_lambda_kinds(w kinds.WithLambda, l kinds.InLambda) {
	assert int(w.kind) == 1
	assert int(w.alias) == 1
	assert int(w.nested) == 1
	assert int(w.renamed) == 2
	assert w.numbers == [2, 3]
	assert l.kinds.map(int(it)) == [0, 1]
	assert l.numbers == [2, 3]
	assert l.sizes == [4]
}

fn test_default_reads_enum_value_of_import() {
	check_generic_kinds(kinds.Generic[int]{})
	check_lambda_kinds(kinds.WithLambda{}, kinds.InLambda{})
}

// A lowered default is a part of the function that creates the struct, where a variable can have
// the name of the import in `deps.Kind.large`.
fn test_default_enum_value_of_generic_struct_not_shadowed_by_caller_local() {
	deps := DepsLocal{
		size: 77
	}
	inner, other := 78, 79
	check_generic_kinds(kinds.Generic[int]{})
	assert deps.size + inner + other == 234
}

fn test_default_enum_value_with_lambda_default_not_shadowed_by_caller_local() {
	deps := DepsLocal{
		size: 77
	}
	inner, other := 78, 79
	w := kinds.WithLambda{}
	assert int(w.kind) == 1
	assert int(w.nested) == 1
	assert int(w.renamed) == 2
	assert deps.size + inner + other == 234
}

fn test_default_enum_value_in_lambda_not_shadowed_by_caller_local() {
	deps := DepsLocal{
		size: 77
	}
	inner, other := 78, 79
	check_lambda_kinds(kinds.WithLambda{}, kinds.InLambda{})
	assert deps.size + inner + other == 234
}

// The program of issue #39219: `sizes.twice(a)`, where `a` is a constant of the module.
fn test_default_passes_constants_to_imported_function() {
	a, b, it := 1000, 2000, 3000
	args := kinds.Arguments{}
	assert args.first == 12
	assert args.second == 14
	assert args.third == 16
	assert a + b + it == 6000
}
