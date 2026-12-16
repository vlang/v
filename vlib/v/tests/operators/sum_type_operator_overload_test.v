// Operators declared on a sum type should be called rather than emitted as C operators.
type Value = int | string

fn (a Value) + (b Value) Value {
	return b
}

fn (a Value) - (_b Value) Value {
	return a
}

fn (a Value) * (_b Value) Value {
	return Value(30)
}

fn (a Value) / (_b Value) Value {
	return Value(40)
}

fn (a Value) % (_b Value) Value {
	return Value(50)
}

fn (a Value) ** (_b Value) Value {
	return Value(60)
}

fn (a Value) < (b Value) bool {
	return (a as int) > (b as int)
}

fn int_value(v Value) int {
	return v as int
}

type EqualValue = int | string

fn (a EqualValue) == (b EqualValue) bool {
	return a.type_name() == b.type_name()
}

type Alias = Value
type DeepAlias = Alias

fn (a DeepAlias) + (b DeepAlias) DeepAlias {
	return b
}

type Num = int

fn (a Num) + (b Num) Num {
	return Num(int(a) + int(b) + 10)
}

struct Pair[T] {
	x T
}

fn (a Pair[T]) + (b Pair[T]) Pair[T] {
	return Pair[T]{ x: a.x + b.x }
}

struct Holder {
	v Value
}

struct Trace {
mut:
	order string
}

fn left(mut trace Trace) Value {
	trace.order += 'L'
	return Value(1)
}

fn right(mut trace Trace) Value {
	trace.order += 'R'
	return Value(2)
}

fn change(mut v Value) Value {
	v = Value(3)
	return Value(2)
}

type Box[T] = T | string

fn same[T](a Box[T], b Box[T]) bool {
	return a == b
}

fn test_sum_type_operator_calls() {
	a := Value(1)
	b := Value(2)
	assert int_value(a + b) == 2
	assert int_value(a - b) == 1
	assert int_value(a * b) == 30
	assert int_value(a / b) == 40
	assert int_value(a % b) == 50
	assert int_value(a ** b) == 60
	assert int_value(Value(1) + Value(2)) == 2
}

fn test_sum_type_ordering() {
	a := Value(3)
	b := Value(1)
	assert a < b
	assert !(a > b)
	assert a <= b
	assert !(a >= b)
	assert b <= b
	assert b >= b
}

fn test_sum_type_operands_evaluate_left_to_right_once() {
	mut trace := Trace{}
	sum_res := left(mut trace) + right(mut trace)
	assert int_value(sum_res) == 2
	assert trace.order == 'LR'
	mut comparison_trace := Trace{}
	cmp_res := left(mut comparison_trace) > right(mut comparison_trace)
	assert cmp_res
	assert comparison_trace.order == 'LR'
	mut v := Value(1)
	diff_res := v - change(mut v)
	assert int_value(diff_res) == 1
	assert int_value(v) == 3
}

fn test_existing_equality_and_alias_operators() {
	assert Value(1) == Value(1)
	assert Value(1) != Value(2)
	assert EqualValue(1) == EqualValue(2)
	assert EqualValue(1) != EqualValue('x')
	assert DeepAlias(Alias(Value(1))) + DeepAlias(Alias(Value(2))) == DeepAlias(Alias(Value(2)))
	assert Num(1) + Num(2) == Num(13)
	assert (Pair[int]{ x: 1 } + Pair[int]{ x: 2 }).x == 3
}

fn test_preserve_smartcast_and_generic_sum_equality() {
	h := Holder{ v: Value(2) }
	if h.v is int {
		assert h.v + 1 == 3
	}
	mut values := [Value(2)]
	if values[0] is int {
		assert values[0] + 1 == 3
	}
	assert same[int](Box[int](1), Box[int](1))
	assert !same[int](Box[int](1), Box[int](2))
}

struct SumOperatorHolder {
mut:
	value Value
}

struct SumOperatorOuter {
mut:
	inner SumOperatorHolder
}

struct SumOperatorGeneric[T] {
mut:
	value T
}

fn sum_operator_index(mut trace Trace, label string, index int) int {
	trace.order += label
	return index
}

fn sum_operator_replace_index(mut values []Value) Value {
	values[0] = Value(99)
	return Value(3)
}

fn sum_operator_grow_index(mut values []Value) Value {
	values << Value(4)
	return Value(3)
}

fn sum_operator_mutate_field(mut h SumOperatorHolder) Value {
	h.value = Value(99)
	return Value(3)
}

fn sum_operator_field_param(mut h SumOperatorHolder, other SumOperatorHolder) {
	h.value += other.value
}

fn test_sum_type_field_and_index_operator_calls() {
	left_h := SumOperatorHolder{ value: Value(1) }
	right_h := SumOperatorHolder{ value: Value(2) }
	assert int_value(left_h.value + right_h.value) == 2
	assert int_value(left_h.value - right_h.value) == 1
	a := [Value(1), Value(2)]
	assert int_value(a[0] + a[1]) == 2
	assert int_value(a[0] - a[1]) == 1
	assert int_value(Alias(Value(1)) + Alias(Value(2))) == 2
	aliases := [Alias(Value(1)), Alias(Value(2))]
	assert int_value(aliases[0] + aliases[1]) == 2
	holder_map := {
		'l': Value(1)
		'r': Value(2)
	}
	left_val := holder_map['l'] or { Value(0) }
	right_val := holder_map['r'] or { Value(0) }
	assert int_value(left_val + right_val) == 2
	mut generic_h := SumOperatorGeneric[Value]{ value: Value(1) }
	other_generic := SumOperatorGeneric[Value]{ value: Value(2) }
	assert int_value(generic_h.value + other_generic.value) == 2
	generic_h.value += other_generic.value
	assert int_value(generic_h.value) == 2
	held := Value(1)
	callback := fn [held] (v Value) Value {
		return held + v
	}
	assert int_value(callback(Value(2))) == 2
}

fn test_sum_type_field_and_index_compound_assign() {
	mut left_h := SumOperatorHolder{ value: Value(1) }
	right_h := SumOperatorHolder{ value: Value(2) }
	left_h.value += right_h.value
	assert int_value(left_h.value) == 2
	mut outer := SumOperatorOuter{ inner: SumOperatorHolder{ value: Value(1) } }
	outer.inner.value += right_h.value
	assert int_value(outer.inner.value) == 2
	mut xs := [Value(1), Value(2)]
	xs[0] += xs[1]
	assert int_value(xs[0]) == 2
	mut aliases := [Alias(Value(1)), Alias(Value(2))]
	aliases[0] += aliases[1]
	assert int_value(Value(aliases[0])) == 2
	mut param_h := SumOperatorHolder{ value: Value(1) }
	sum_operator_field_param(mut param_h, right_h)
	assert int_value(param_h.value) == 2
}

fn test_sum_type_index_side_effects_and_snapshot() {
	mut order := Trace{}
	xs := [Value(1), Value(2)]
	indexed_sum := xs[sum_operator_index(mut order, 'L', 0)] +
		xs[sum_operator_index(mut order, 'R', 1)]
	assert int_value(indexed_sum) == 2
	assert order.order == 'LR'
	mut items := [Value(1), Value(2)]
	ys := [Value(2)]
	mut write_order := Trace{}
	items[sum_operator_index(mut write_order, 'L', 0)] +=
		ys[sum_operator_index(mut write_order, 'R', 0)]
	assert write_order.order == 'LR'
	assert int_value(items[0]) == 2
	mut replacement := [Value(1)]
	replacement[0] -= sum_operator_replace_index(mut replacement)
	assert int_value(replacement[0]) == 1
	mut growth := [Value(1)]
	growth[0] += sum_operator_grow_index(mut growth)
	assert int_value(growth[0]) == 3
	assert growth.len == 2
	mut holder := SumOperatorHolder{ value: Value(1) }
	holder.value -= sum_operator_mutate_field(mut holder)
	assert int_value(holder.value) == 1
}

struct SumOperatorIndexState {
mut:
	index int
}

fn sum_operator_change_index(mut state SumOperatorIndexState) Value {
	state.index = 1
	return Value(2)
}

fn test_sum_type_index_location_is_captured_before_rhs() {
	mut items := [Value(1), Value(99)]
	mut state := SumOperatorIndexState{}
	items[state.index] += sum_operator_change_index(mut state)
	assert int_value(items[0]) == 2
	assert int_value(items[1]) == 99
	assert state.index == 1
}

type IndexAliasWithOwnOperator = Value

fn (a IndexAliasWithOwnOperator) + (_b IndexAliasWithOwnOperator) IndexAliasWithOwnOperator {
	return IndexAliasWithOwnOperator(Value(77))
}

fn test_indexed_alias_operator_takes_precedence_over_sum_operator() {
	mut aliases := [IndexAliasWithOwnOperator(Value(1)), IndexAliasWithOwnOperator(Value(2))]
	aliases[0] += aliases[1]
	assert int_value(Value(aliases[0])) == 77
}

fn test_sum_index_match_rhs_remains_typed() {
	mut values := [Value(1)]
	x := 2
	values[0] += match x {
		1 { Value(3) }
		else { Value(8) }
	}
	assert int_value(values[0]) == 8
}

struct SumOperatorPlainCell {
	value int
}

fn (a SumOperatorPlainCell) + (b SumOperatorPlainCell) SumOperatorPlainCell {
	return SumOperatorPlainCell{ value: a.value + b.value }
}

fn sum_operator_rewrite_plain_cell(mut cells []SumOperatorPlainCell) SumOperatorPlainCell {
	cells[0] = SumOperatorPlainCell{ value: 99 }
	return SumOperatorPlainCell{ value: 2 }
}

fn test_non_sum_indexed_compound_assign_unchanged() {
	mut cells := [SumOperatorPlainCell{ value: 1 }]
	cells[0] += sum_operator_rewrite_plain_cell(mut cells)
	assert cells[0].value == 3
}

struct NonSumIndexedAliasCell {
	value int
}

type NonSumIndexedAlias = NonSumIndexedAliasCell

fn (a NonSumIndexedAlias) + (b NonSumIndexedAlias) NonSumIndexedAlias {
	return NonSumIndexedAlias(NonSumIndexedAliasCell{
		value: NonSumIndexedAliasCell(a).value + NonSumIndexedAliasCell(b).value + 100
	})
}

fn rewrite_non_sum_indexed_alias(mut values []NonSumIndexedAlias) NonSumIndexedAlias {
	values[0] = NonSumIndexedAlias(NonSumIndexedAliasCell{ value: 50 })
	return NonSumIndexedAlias(NonSumIndexedAliasCell{ value: 2 })
}

fn test_non_sum_alias_indexed_compound_assign_preserves_existing_behavior() {
	mut values := [NonSumIndexedAlias(NonSumIndexedAliasCell{ value: 1 })]
	values[0] += rewrite_non_sum_indexed_alias(mut values)
	assert NonSumIndexedAliasCell(values[0]).value == 103
}

struct SumOperatorNestedPosition {
mut:
	outer int
	inner int
}

fn change_sum_operator_nested_position(mut position SumOperatorNestedPosition) Value {
	position.outer = 1
	position.inner = 1
	return Value(2)
}

fn test_sum_nested_index_location_is_captured_before_rhs() {
	mut rows := [[Value(1), Value(7)], [Value(8), Value(9)]]
	mut position := SumOperatorNestedPosition{}
	rows[position.outer][position.inner] += change_sum_operator_nested_position(mut position)
	assert int_value(rows[0][0]) == 2
	assert int_value(rows[1][0]) == 8
	assert int_value(rows[1][1]) == 9
}

fn advance_outer_and_return_inner(mut position SumOperatorNestedPosition) int {
	position.outer = 1
	return 1
}

struct SumOperatorRowBox {
mut:
	items []Value
}

fn advance_outer_and_return_inner_or_err(mut position SumOperatorNestedPosition) !int {
	position.outer = 1
	return 1
}

fn test_sum_nested_index_evaluates_outer_before_side_effectful_inner() ! {
	mut rows := [[Value(1), Value(7)], [Value(8), Value(9)]]
	mut position := SumOperatorNestedPosition{ outer: 0, inner: 0 }
	rows[position.outer][advance_outer_and_return_inner(mut position)] += Value(2)
	assert int_value(rows[0][1]) == 2
	assert int_value(rows[1][1]) == 9
	assert position.outer == 1

	mut rows2 := [[Value(1), Value(7)], [Value(8), Value(9)]]
	mut pos2 := SumOperatorNestedPosition{ outer: 0, inner: 0 }
	cond := true
	rows2[pos2.outer][if cond { advance_outer_and_return_inner(mut pos2) } else { 0 }] += Value(2)
	assert int_value(rows2[0][1]) == 2
	assert int_value(rows2[1][1]) == 9
	assert pos2.outer == 1

	mut boxes := [SumOperatorRowBox{ items: [Value(1), Value(7)] },
		SumOperatorRowBox{ items: [Value(8), Value(9)] }]
	mut pos3 := SumOperatorNestedPosition{ outer: 0, inner: 0 }
	boxes[pos3.outer].items[advance_outer_and_return_inner(mut pos3)] += Value(2)
	assert int_value(boxes[0].items[1]) == 2
	assert int_value(boxes[1].items[1]) == 9
	assert pos3.outer == 1

	mut rows4 := [[Value(1), Value(7)], [Value(8), Value(9)]]
	mut pos4 := SumOperatorNestedPosition{ outer: 0, inner: 0 }
	kind := 1
	rows4[pos4.outer][match kind {
		1 { advance_outer_and_return_inner_or_err(mut pos4)! }
		else { 0 }
	}] += Value(2)
	assert int_value(rows4[0][1]) == 2
	assert int_value(rows4[1][1]) == 9
	assert pos4.outer == 1

	mut fixed := [Value(1), Value(7)]!
	fixed[1..][0] += Value(2)
	assert int_value(fixed[0]) == 1
	assert int_value(fixed[1]) == 2
}

fn add_mut_sum_param(mut a Value, b Value) Value {
	return a + b
}

fn sum_operator_make_heap_str(prefix string, n int) string {
	return prefix + 'x'.repeat(n)
}

fn sum_operator_mutate_owned_holder(mut h SumOperatorHolder) Value {
	h.value = Value(sum_operator_make_heap_str('replaced_', 64))
	return Value(sum_operator_make_heap_str('rhs_', 64))
}

struct SumOperatorPtrHolder {
mut:
	ptr &SumOperatorHolder
}

fn sum_operator_redirect_ptr(mut h SumOperatorPtrHolder, next &SumOperatorHolder) Value {
	h.ptr.value = Value(99)
	h.ptr = next
	return Value(2)
}

fn advance_outer_and_return_neg_one(mut position SumOperatorNestedPosition) int {
	position.outer = 1
	return -1
}

struct SumOperatorPanicCapture {
mut:
	msg string
}

fn sum_operator_capture_panic(f fn (), mut out SumOperatorPanicCapture) {
	defer {
		if r := recover() {
			out.msg = r
		}
	}
	f()
}

fn sum_operator_append_holder(mut items []SumOperatorHolder) Value {
	items << SumOperatorHolder{ value: Value(99) }
	return Value(2)
}

fn test_sum_type_indexed_selector_and_owned_variant_compound_assign() {
	mut holders := [SumOperatorHolder{ value: Value(1) }, SumOperatorHolder{ value: Value(7) }]
	mut state := SumOperatorIndexState{}
	holders[state.index].value += sum_operator_change_index(mut state)
	assert int_value(holders[0].value) == 2
	assert int_value(holders[1].value) == 7
	assert state.index == 1

	mut owned := SumOperatorHolder{ value: Value(sum_operator_make_heap_str('orig_', 64)) }
	owned.value -= sum_operator_mutate_owned_holder(mut owned)
	assert (owned.value as string) == 'orig_' + 'x'.repeat(64)

	mut first_cell := SumOperatorHolder{ value: Value(11) }
	mut second_cell := SumOperatorHolder{ value: Value(77) }
	mut ptr_holder := SumOperatorPtrHolder{ ptr: &first_cell }
	ptr_holder.ptr.value -= sum_operator_redirect_ptr(mut ptr_holder, &second_cell)
	assert int_value(first_cell.value) == 11
	assert int_value(second_cell.value) == 77
	assert ptr_holder.ptr == &second_cell

	mut deref_first := SumOperatorHolder{ value: Value(13) }
	mut deref_second := SumOperatorHolder{ value: Value(79) }
	mut deref_holder := SumOperatorPtrHolder{ ptr: &deref_first }
	// Explicit dereference of a valid stack pointer to verify writeback target snapshotting.
	unsafe {
		(*deref_holder.ptr).value -= sum_operator_redirect_ptr(mut deref_holder, &deref_second)
	}
	assert int_value(deref_first.value) == 13
	assert int_value(deref_second.value) == 79
	assert deref_holder.ptr == &deref_second

	mut gated_rows := [[Value(1), Value(7)], [Value(8), Value(9)]]
	mut gated_pos := SumOperatorNestedPosition{ outer: 0, inner: 0 }
	gated_rows[gated_pos.outer]#[-1] += change_sum_operator_nested_position(mut gated_pos)
	assert int_value(gated_rows[0][1]) == 2
	assert int_value(gated_rows[1][1]) == 9
	assert gated_pos.outer == 1

	mut gated_rows2 := [[Value(1), Value(7)], [Value(8), Value(9)]]
	mut gated_pos2 := SumOperatorNestedPosition{ outer: 0, inner: 0 }
	gated_rows2[gated_pos2.outer]#[advance_outer_and_return_neg_one(mut gated_pos2)] += Value(2)
	assert int_value(gated_rows2[0][1]) == 2
	assert int_value(gated_rows2[1][1]) == 9
	assert gated_pos2.outer == 1

	mut growing := [SumOperatorHolder{ value: Value(1) }, SumOperatorHolder{ value: Value(7) }]
	growing.last().value += sum_operator_append_holder(mut growing)
	assert growing.len == 3
	assert int_value(growing[0].value) == 1
	assert int_value(growing[1].value) == 2
	assert int_value(growing[2].value) == 99

	mut first_panic := SumOperatorPanicCapture{}
	sum_operator_capture_panic(fn () {
		mut empty := []SumOperatorHolder{}
		empty.first().value += sum_operator_append_holder(mut empty)
	}, mut first_panic)
	assert first_panic.msg == 'array.first: array is empty'

	mut last_panic := SumOperatorPanicCapture{}
	sum_operator_capture_panic(fn () {
		mut empty := []SumOperatorHolder{}
		empty.last().value += sum_operator_append_holder(mut empty)
	}, mut last_panic)
	assert last_panic.msg == 'array.last: array is empty'
}

fn test_sum_type_mut_param_and_pointer_arithmetic() {
	mut a := Value(1)
	b := Value(2)
	mut_param_res := add_mut_sum_param(mut a, b)
	assert int_value(mut_param_res) == 2
	xs := [Value(10), Value(20)]
	// Pointer arithmetic on contiguous elements of `xs` must not dispatch to `Value.+`/`Value.-`.
	unsafe {
		p0 := &xs[0]
		p1 := p0 + 1
		assert p1 - p0 == 1
		assert int_value(*p1) == 20
	}
}
