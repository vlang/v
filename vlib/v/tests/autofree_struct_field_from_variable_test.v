// vtest vflags: -autofree -gc none
import os

// A struct field set from a variable must store a copy: dropping the struct must
// not free a borrowed parameter, or a local that is still used afterwards.

struct Value {
	s string
}

fn (mut v Value) free() {}

struct Compiler {
	params map[string]Value
}

fn (c Compiler) count() int {
	return c.params.len
}

struct Bag {
	name  string
	items []string
	inner Value
}

struct Outer {
	c Compiler
	b Bag
}

fn compile(params map[string]Value) int {
	c := Compiler{
		params: params
	}
	return c.count()
}

fn bag(name string, items []string, inner Value) int {
	b := Bag{
		name:  name
		items: items
		inner: inner
	}
	return b.name.len + b.items.len + b.inner.s.len
}

fn local_still_used(n int) string {
	items := ['a'.repeat(n), 'b'.repeat(n)]
	b := Bag{
		items: items
	}
	assert b.items.len == 2
	return items.join(',')
}

fn nested(params map[string]Value, name string) int {
	o := Outer{
		c: Compiler{
			params: params
		}
		b: Bag{
			name: name
		}
	}
	return o.c.count() + o.b.name.len
}

fn test_borrowed_map_parameter() {
	params := {
		'a': Value{'x'.repeat(3)}
	}
	assert compile(params) == 1
	assert compile(params) == 1
	assert params['a'].s == 'xxx'
}

fn test_borrowed_parameters_of_each_kind() {
	name := 'n'.repeat(2)
	items := ['i'.repeat(2)]
	inner := Value{'v'.repeat(2)}
	assert bag(name, items, inner) == 5
	assert bag(name, items, inner) == 5
	assert name == 'nn'
	assert items == ['ii']
	assert inner.s == 'vv'
}

fn test_local_used_after_the_struct() {
	assert local_still_used(2) == 'aa,bb'
}

fn test_nested_struct_literal() {
	params := {
		'a': Value{'x'.repeat(3)}
	}
	name := 'n'.repeat(4)
	assert nested(params, name) == 5
	assert nested(params, name) == 5
	assert params['a'].s == 'xxx'
	assert name == 'nnnn'
}

// A type with its own free() and an integer or pointer field may hold a resource
// handle, which a default clone would only copy. It is copied with its own clone(),
// and without one it still moves, so it is freed once.
struct Handle {
	id    int
	frees &int = unsafe { nil }
}

fn (h &Handle) free() {
	if h.frees != unsafe { nil } {
		unsafe {
			(*h.frees)++
		}
	}
}

struct ClonedHandle {
	id    int
	frees &int = unsafe { nil }
}

fn (h &ClonedHandle) free() {
	if h.frees != unsafe { nil } {
		unsafe {
			(*h.frees)++
		}
	}
}

fn (h &ClonedHandle) clone() ClonedHandle {
	return ClonedHandle{
		id:    h.id
		frees: h.frees
	}
}

struct HandleBox {
	h Handle
}

struct ClonedBox {
	h ClonedHandle
}

fn boxed_id(h ClonedHandle) int {
	b := ClonedBox{
		h: h
	}
	return b.h.id
}

fn test_handle_without_clone_is_freed_once() {
	mut frees := 0
	{
		h := Handle{
			id:    1
			frees: &frees
		}
		b := HandleBox{
			h: h
		}
		assert b.h.id == 1
	}
	assert frees == 1
}

fn test_handle_with_clone_is_copied() {
	mut frees := 0
	{
		h := ClonedHandle{
			id:    2
			frees: &frees
		}
		assert boxed_id(h) == 2
		assert boxed_id(h) == 2
		assert h.id == 2
		assert frees == 2
	}
	assert frees == 3
}

// `...name` copies the fields the literal doesn't set from a variable that is still
// used, and freed, by its owner.
struct Name {
	a string
	b string
}

struct Column {
	name Name
	ref  ?&int
}

struct Table {
	name    Name
	columns []Column
}

// Runtime strings: a constant folds into a literal, which is never freed.
fn text(s string) string {
	return s.repeat(os.args.len + 1)
}

fn spread_in_loop(base Name, cols []string) Table {
	name := Name{
		...base
		b: base.b + '!'
	}
	mut columns := []Column{}
	for col in cols {
		columns << Column{
			name: Name{
				...name
				b: col
			}
		}
	}
	return Table{
		name:    name
		columns: columns
	}
}

fn spread_parameter(base Name, cols []string) []Column {
	mut columns := []Column{}
	for col in cols {
		columns << Column{
			name: Name{
				...base
				b: col
			}
		}
	}
	return columns
}

fn test_spread_of_a_variable() {
	base := Name{text('x'), text('y')}
	cols := [text('c'), text('d')]
	for _ in 0 .. 3 {
		t := spread_in_loop(base, cols)
		assert t.name.a == 'xx'
		assert t.name.b == 'yy!'
		assert t.columns.map(it.name.a) == ['xx', 'xx']
		assert t.columns.map(it.name.b) == ['cc', 'dd']
		columns := spread_parameter(base, cols)
		assert columns.map(it.name.a) == ['xx', 'xx']
	}
	assert base.a == 'xx'
	assert cols == ['cc', 'dd']
}
