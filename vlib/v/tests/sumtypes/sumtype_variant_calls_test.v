struct MotionEvent {}

struct ButtonEvent {}

struct WheelEvent {}

type Event = ButtonEvent | MotionEvent | WheelEvent

type GameEvent = ButtonEvent | MotionEvent

fn test_pass_matched_event_to_subset_sumtype() {
	be := ButtonEvent{}
	assert handle_event(be) == true
	e := Event(be)
	assert handle_event(e) == true
	match e {
		MotionEvent {
			assert handle_game_event(e) == true
		}
		ButtonEvent {
			assert handle_game_event(e) == true
		}
		else {}
	}
}

fn handle_game_event(ge GameEvent) bool {
	is_button_event := ge is ButtonEvent
	return is_button_event
}

fn handle_event(e Event) bool {
	is_button_event := e is ButtonEvent
	return is_button_event
}

struct Foo {
	foo i32
}

struct Bar {
	bar f32
}

type Foobar = Bar | Foo

fn match_sum(sum Foobar) {
	match sum {
		Foo {
			sum_foo(sum)
		}
		Bar {
			sum_bar(sum)
		}
	}
}

fn sum_foo(i &Foo) {
	assert true
}

fn sum_bar(i Bar) {
	assert true
}

fn test_pass_matched_variant_by_pointer_or_value() {
	match_sum(Foo{ foo: 5 })
	match_sum(Bar{ bar: 5 })
}

struct Int {
mut:
	i int
}

struct String {
mut:
	s string
}

type Sum = Int | String

fn init(mut s Sum) {
	match mut s {
		Int { s.i = 0 }
		String { s.s = '' }
	}
}

fn init_int(mut i Int) {
	i.i = 0
}

fn test_mutate_matched_sumtype_argument() {
	mut i := Sum(Int{
		i: 333
	})
	mut s := Sum(String{
		s: 'string'
	})
	assert (i as Int).i == 333
	assert (s as String).s == 'string'
	init(mut i)
	init(mut s)
	assert (i as Int).i == 0
	assert (s as String).s == ''
	if mut i is Int {
		init_int(mut i)
	}
	assert (i as Int).i == 0
}

struct None {}

type Myfn = fn (int) int

type Myfnfact = fn () Myfn

type Maybefnfact = Myfnfact | None

// Myfn
fn abc(i int) int {
	return i
}

// create Myfn
fn myfnfact() Myfn {
	return abc
}

// run fn if exists
fn run(mmff Maybefnfact) string {
	match mmff {
		Myfnfact {
			r := mmff()
			return 'yes fn: ${r}'
		}
		None {
			return 'None fn'
		}
	}
}

fn test_sumtype_with_alias_fntype_fn_call() {
	r1 := myfnfact()(1)
	println(r1)
	assert r1 == 1

	r2 := run(None{})
	println(r2)
	assert r2 == 'None fn'

	r3 := run(myfnfact)
	println(r3)
	assert r3 == 'yes fn: fn (int) int'
}

type Sumtype = string | int
type DemoType[T] = T | fn() T

fn generic_fn[T]() ?T {
	a := Sumtype('123')
	if a is T {
		return a
	}

	b := Sumtype(123)
	if b is T {
		return b
	}

	return none
}

fn test_check_generic_sumtype_variant() {
	assert '${generic_fn[string]()}' == "Option('123')"
	assert '${generic_fn[int]()}' == 'Option(123)'
}

fn is_function_type[T](data DemoType[T]) bool {
	_ = data
	$if T is $function {
		return true
	} $else {
		return false
	}
}

fn test_generic_sumtype_function_inference() {
	assert is_function_type[string]('test string') == false
	assert is_function_type[string](fn () string {
		return 'function test string'
	}) == false

	_ = is_function_type('test string')
	_ = is_function_type(fn () string {
		return 'function test string'
	})
}
