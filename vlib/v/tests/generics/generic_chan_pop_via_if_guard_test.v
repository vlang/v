// Regression test for https://github.com/vlang/v/issues/27205
//
// A generic struct with a `chan T` field, popped through a variable that is
// bound by a map-index `if`-guard (`if w := c.waiters[id] { ... <-w.c.c ... }`).
// The body of such a generic method is generated once per concrete type. The
// channel element type must follow the current instantiation; previously it
// leaked the concrete type of a *different* instantiation, producing invalid C.
module main

import time

struct Inner[T] {
	c chan T
}

struct Waiter[T] {
	c Inner[T]
}

struct Controller[T] {
mut:
	waiters map[int]Waiter[T]
}

fn (mut c Controller[T]) add(id int) {
	c.waiters[id] = Waiter[T]{
		c: Inner[T]{
			c: chan T{cap: 1}
		}
	}
}

fn (mut c Controller[T]) emit(id int, e T) {
	if w := c.waiters[id] {
		w.c.c <- e
	}
}

// bare channel pop through an `if`-guard bound variable
fn (mut c Controller[T]) recv(id int) ?T {
	if w := c.waiters[id] {
		return <-w.c.c
	}
	return none
}

// `select`-based channel pop through an `if`-guard bound variable
fn (mut c Controller[T]) recv_select(id int) ?T {
	if w := c.waiters[id] {
		select {
			r := <-w.c.c {
				return r
			}
			500 * time.millisecond {
				return none
			}
		}
	}
	return none
}

struct EvA {
	a int
}

struct EvB {
	b string
}

fn test_generic_chan_pop_via_if_guard() {
	mut ca := Controller[EvA]{}
	ca.add(0)
	mut cb := Controller[EvB]{}
	cb.add(0)

	ca.emit(0, EvA{ a: 42 })
	cb.emit(0, EvB{ b: 'hello' })

	ra := ca.recv(0) or { EvA{} }
	assert ra.a == 42

	rb := cb.recv(0) or { EvB{} }
	assert rb.b == 'hello'
}

fn test_generic_chan_select_via_if_guard() {
	mut ca := Controller[EvA]{}
	ca.add(0)
	mut cb := Controller[EvB]{}
	cb.add(0)

	ca.emit(0, EvA{ a: 7 })
	cb.emit(0, EvB{ b: 'world' })

	ra := ca.recv_select(0) or { EvA{} }
	assert ra.a == 7

	rb := cb.recv_select(0) or { EvB{} }
	assert rb.b == 'world'
}

fn mk_chan[T](f fn () T) chan T {
	gench := chan T{cap: 1}
	// // This does not work, yet
	// go fn(ch2 chan T, f2 fn() T) {
	//     res := f2()
	//     ch2 <- res
	// }(gench, f)
	return gench
}

fn g(x f64, y f64) f64 {
	return x * x + y * y
}

fn test_generic_chan_return() {
	ch := mk_chan[f64](fn () f64 {
		return g(3, 4)
	})
	ch <- 13.4
	res := <-ch
	assert res == 13.4
}

struct In[T] {
	source chan T
}

fn emit[T](s In[T], ar []T) {
	for _, i in ar {
		s.source <- i
	}
}

fn from[T](ar []T) In[T] {
	s := In[T]{}

	spawn emit(s, ar)

	return s
}

fn (i In[T]) get() T {
	return <-i.source
}

fn test_spawn_with_generic_chan() {
	v := from[int]([1]).get()

	assert v == 1
}

// Regression test for https://github.com/vlang/v/issues/30842
//
// A generic fn with a `chan T` parameter, called without explicit type
// arguments, was type checked but never instantiated for the C backend:
// `T` was not inferred from the channel argument's element type.

struct Msg {
	text string
}

fn identity_chan[T](ch chan T) chan T {
	return ch
}

fn chan_elem_default[T](_ch chan T) T {
	return T{}
}

fn first_of[T](ch chan T) T {
	return <-ch
}

fn count_of[T](items []T) int {
	return items.len
}

fn test_implicit_chan_identity() {
	ch := chan string{cap: 2}
	x := identity_chan(ch)
	ch <- 'a'
	assert <-x == 'a'
	assert typeof(x).name == 'chan string'
}

fn test_implicit_chan_int() {
	ch := chan int{cap: 1}
	ch <- 42
	assert first_of(ch) == 42
	assert chan_elem_default(ch) == 0
}

fn test_implicit_chan_struct_elem() {
	ch := chan Msg{cap: 1}
	ch <- Msg{
		text: 'hello'
	}
	m := first_of(ch)
	assert m.text == 'hello'
	assert chan_elem_default(ch).text == ''
}

fn test_implicit_chan_nested_call() {
	ch := chan string{cap: 2}
	ch <- 'x'
	ch <- 'y'
	// the inner implicit call's return type feeds the outer inference
	y := identity_chan(identity_chan(ch))
	assert <-y == 'x'
	assert first_of(identity_chan(ch)) == 'y'
}

fn test_explicit_chan_still_works() {
	ch := chan string{cap: 1}
	ch <- 'e'
	assert <-identity_chan[string](ch) == 'e'
}
