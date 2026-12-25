// A `mut` receiver that is a call returning a reference has to change the value
// the reference points to, also when the type argument is a composite type.
struct Box[T] {
mut:
	v T
	n int
}

fn (mut b Box[T]) add() {
	b.n++
}

struct Holder[T] {
	b &Box[T]
}

fn (h &Holder[T]) box() &Box[T] {
	return h.b
}

struct ListHolder {
	b &Box[[]string]
}

fn (h &ListHolder) box() &Box[[]string] {
	return h.b
}

fn same[T](b &Box[T]) &Box[T] {
	return b
}

fn list_box(b &Box[[]string]) &Box[[]string] {
	return b
}

fn test_mut_method_on_plain_call() {
	b := &Box[[]string]{}
	list_box(b).add()
	list_box(b).add()
	assert b.n == 2
}

fn test_mut_method_on_method_call() {
	h := ListHolder{
		b: &Box[[]string]{}
	}
	h.box().add()
	assert h.b.n == 1
}

fn check_generic[T]() {
	b := &Box[T]{}
	same(b).add()
	assert b.n == 1
	h := Holder[T]{
		b: b
	}
	h.box().add()
	assert b.n == 2
}

fn test_mut_method_on_generic_call() {
	check_generic[int]()
	check_generic[string]()
	check_generic[[]int]()
	check_generic[[]string]()
	check_generic[map[string]int]()
}

struct Embedding[T] {
	Box[T]
}

fn (e &Embedding[T]) me() &Embedding[T] {
	return e
}

struct Counter {
mut:
	log []string
}

fn (mut c Counter) note(s string) {
	c.log << s
}

struct App {
	Counter
}

fn (a &App) me() &App {
	return a
}

struct Outer {
	App
}

fn outer(o &Outer) &Outer {
	return o
}

fn test_promoted_mut_method_on_call() {
	a := &App{}
	a.me().note('a')
	a.me().note('b')
	assert a.log == ['a', 'b']
	o := &Outer{}
	outer(o).note('c')
	assert o.log == ['c']
	e := &Embedding[[]string]{}
	e.me().add()
	assert e.n == 1
}
