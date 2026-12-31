// Regression coverage for explicit type arguments on a generic call that is made from inside
// another generic function.
//
// The enclosing function's return type (and its own generic arguments) must never replace an
// explicit `fn_name[Type]` list when the nested call has nothing to infer from.

type Sum = int | string

struct Box {
	v int
}

fn make_it[X]() X {
	return X{}
}

fn make_from_string[X](_s string) X {
	return X{}
}

fn make_result[X](_s string) !X {
	return X{}
}

fn make_option[X](_s string) ?X {
	return X{}
}

// The enclosing generic parameter is deliberately named `T` here and `X` in the callees, and
// `same_name_param` reuses `T` for both, so a name collision cannot leak the caller's argument.
fn same_name_param[T]() T {
	return T{}
}

fn outer_returns_string[T](_unused T) string {
	v := make_it[Sum]()
	return typeof(v).name
}

fn outer_returns_box[T](_unused T) string {
	v := make_it[Box]()
	return typeof(v).name
}

fn outer_with_arg[T](_unused T) string {
	v := make_from_string[Sum]('x')
	return typeof(v).name
}

fn outer_with_result[T](_unused T) string {
	v := make_result[Sum]('x') or { return 'failed' }
	return typeof(v).name
}

fn outer_with_option[T](_unused T) string {
	v := make_option[Sum]('x') or { return 'failed' }
	return typeof(v).name
}

fn outer_same_generic_name[T](_unused T) string {
	v := same_name_param[Sum]()
	return typeof(v).name
}

fn test_explicit_type_args_survive_inside_generic_fn() {
	assert outer_returns_string(1) == 'Sum'
	assert outer_returns_string('s') == 'Sum'
	assert outer_returns_string(Box{}) == 'Sum'
	assert outer_returns_box(1) == 'Box'
	assert outer_with_arg(1) == 'Sum'
	assert outer_with_result(1) == 'Sum'
	assert outer_with_option(1) == 'Sum'
}

fn test_explicit_type_args_ignore_matching_generic_param_names() {
	assert outer_same_generic_name(1) == 'Sum'
	assert outer_same_generic_name('s') == 'Sum'
}

// A nested call without explicit type arguments still has to be re-inferred for every
// specialization of its caller.
fn passthrough[T]() T {
	return make_it()
}

fn test_implicit_nested_generic_calls_are_still_retargeted() {
	assert passthrough[int]() == 0
	assert passthrough[string]() == ''
	assert typeof(passthrough[Box]()).name == 'Box'
}

// Regression coverage for explicit type arguments that only pin some of a callee's generic
// parameters, on a call made from inside another generic function.
//
// Positions fixed by the explicit list must survive in every specialization of the caller, even
// when the remaining positions are inferable from a value argument and the caller reuses one of the
// callee's generic parameter names.

fn pick[A, B](_b B) string {
	return '${typeof[A]().name}/${typeof[B]().name}'
}

// `A` deliberately shadows the callee's first generic parameter name.
fn pick_caller[A](value A) string {
	return pick[string, int](value)
}

fn test_explicit_args_survive_when_another_param_is_inferable() {
	assert pick[string, int](1) == 'string/int'
	assert pick_caller(1) == 'string/int'
}

type AliasedInt = int

fn (value AliasedInt) next_alias() AliasedInt {
	return AliasedInt(int(value) + 1)
}

fn nested_alias_value[T](value T) T {
	return value.next_alias()
}

fn explicit_alias_value[T](value T) T {
	return value.next_alias()
}

fn nested_alias_call[T](value T) AliasedInt {
	return explicit_alias_value[AliasedInt](nested_alias_value(value))
}

fn test_explicit_outer_call_keeps_nested_inferred_alias() {
	// Both generic callees need the alias's method, including the nested call
	// whose type argument is inferred inside the instantiated generic body.
	actual := nested_alias_call(AliasedInt(40))
	assert actual == AliasedInt(42)
	assert typeof(actual).name == 'AliasedInt'
}

// Instantiating the caller with an alias makes this clone infer `AliasedInt` for `B`, which differs
// from the `int` the explicit list fixed. That inference is not evidence against the list: the call
// stays bound to `pick[string, int]`.
fn test_explicit_args_survive_when_inference_disagrees() {
	assert pick_caller(AliasedInt(3)) == 'string/int'
	assert pick_caller(1) == 'string/int'
}

struct Holder[T] {
	value T
}

fn (_h Holder[T]) tagged[U](_u U) string {
	return '${typeof[T]().name}/${typeof[U]().name}'
}

// Method-level generics are the one place V accepts a partial explicit list: the receiver's `T` is
// inferred from the receiver and only the trailing arguments are spelled out.
fn method_caller[T](value T) string {
	h := Holder[string]{}
	return h.tagged[int](1) + ' ' + h.tagged(value)
}

fn test_partial_explicit_method_generics_survive_inside_generic_fn() {
	h := Holder[string]{}
	assert h.tagged[int](1) == 'string/int'
	assert method_caller(1.5) == 'string/int string/f64'
	assert method_caller(7) == 'string/int string/int'
}

fn (_h &Holder[T]) tagged_ref[U](_u U) string {
	return '${typeof[T]().name}/${typeof[U]().name}'
}

fn (_h Holder[T]) own_first[U, T](_u U) string {
	return '${typeof[T]().name}/${typeof[U]().name}'
}

// The full list has the parameters of the receiver before those of the method, `[T, U]`. A method
// that declares the receiver's parameters itself takes them in the order of its declaration.
fn full_method_list_caller[U, T](u U, value T) []string {
	h := Holder[string]{}
	of_t := Holder[T]{
		value: value
	}
	return [
		h.tagged[string, int](1),
		h.tagged[string, U](u),
		of_t.tagged[T, U](u),
		of_t.tagged[U](u),
		of_t.tagged_ref[T, U](u),
		of_t.own_first[U, T](u),
	]
}

fn test_full_explicit_method_generics_inside_generic_fn() {
	h := Holder[string]{}
	assert h.tagged[string, int](1) == 'string/int'
	assert h.own_first[int, string](1) == 'string/int'
	assert full_method_list_caller(1.5, true) == ['string/int', 'string/f64', 'bool/f64', 'bool/f64',
		'bool/f64', 'bool/f64']
	assert full_method_list_caller('s', 1) == ['string/int', 'string/string', 'int/string', 'int/string',
		'int/string', 'int/string']
}

// Regression coverage for implicit nested generic calls in a generic body that is instantiated with
// several outer types.
//
// The template node is shared between instances, so a nested callee may already name the
// specialization chosen while transforming an earlier instance. Every later instance must still be
// retargeted, and that must stay true alongside the pinning of explicit `fn_name[Type]` callees.

fn tag[X](_x X) string {
	return typeof[X]().name
}

// Both spellings target the same callee from one shared template: the explicit call is pinned to
// `string` for every instance, while the implicit one has to follow `T`.
fn mixed[T](v T) string {
	explicit := tag[string]('literal')
	implicit := tag(v)
	return '${explicit}/${implicit}'
}

fn test_implicit_call_retargets_while_explicit_call_stays_pinned() {
	assert mixed(1) == 'string/int'
	assert mixed(2.5) == 'string/f64'
	assert mixed('s') == 'string/string'
}

// The nested call takes no arguments, so its type argument comes from the enclosing return type and
// changes with every instance.
fn relay[T]() T {
	return make_it()
}

fn test_argumentless_implicit_call_follows_each_instance() {
	assert relay[int]() == 0
	assert relay[string]() == ''
	assert relay[f64]() == 0.0
}

// Same shape behind a closure, which is the case the retarget path calls out explicitly.
fn closured[T](v T) string {
	f := fn [v] [T]() string {
		return tag(v)
	}
	return f()
}

fn test_implicit_call_inside_cloned_closure_retargets() {
	assert closured(1) == 'int'
	assert closured('s') == 'string'
	assert closured(2.5) == 'f64'
}

// Regression test for https://github.com/vlang/v/issues/28889:
// a local initialized from an inferred generic call inside a generic body
// must keep the specialized type when it is used in a later generic call.
fn load[T](value &T) T {
	// Dereferencing a `&T` needs `unsafe`; the pointer parameter mirrors the
	// issue, where `T` is inferred from `&bar.value`.
	return unsafe { *value }
}

fn store[T](mut destination T, value T) {
	destination = value
}

struct Counter[T] {
mut:
	value uint
}

fn (mut c Counter[T]) step() {
	value := load(&c.value)
	store(mut &c.value, (value + 1) & 7)
}

fn bitwise_ops[T](start uint) uint {
	mut v := start
	value := load(&v)
	store(mut &v, value | 8)
	next := load(&v)
	store(mut &v, next ^ 1)
	return v
}

fn test_generic_receiver_method_uses_inferred_generic_call_result() {
	mut c := Counter[int]{}
	for _ in 0 .. 9 {
		c.step()
	}
	assert c.value == 1
}

fn test_generic_fn_uses_inferred_generic_call_result() {
	assert bitwise_ops[int](3) == 10
	assert bitwise_ops[string](8) == 9
}
