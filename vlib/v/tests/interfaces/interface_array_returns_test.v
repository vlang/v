interface IValue {
	value() [2]int
}

struct Speed {
	data [2]int
}

fn (s Speed) value() [2]int {
	return s.data
}

fn get_value(v IValue) [2]int {
	return v.value()
}

fn test_interface_fixed_array_return() {
	s := Speed{[35, 36]!}
	assert get_value(s) == [35, 36]!
}

type Value = int | string

interface Connection {
mut:
	select() ![][]Value
}

interface TransactionalConnection {
	Connection
mut:
	begin() !
}

struct Backend {}

fn (mut backend Backend) select() ![][]Value {
	return [[Value(42), Value('row')]]
}

fn (mut backend Backend) begin() ! {}

struct Inner {
mut:
	conn TransactionalConnection
}

struct Transaction {
mut:
	inner &Inner
}

fn (mut tx Transaction) select() ![][]Value {
	return tx.inner.conn.select()
}

fn select() int { return 99 }

fn check_inherited_interface_return() ! {
	assert select() == 99
	mut tx := Transaction{
		inner: &Inner{ conn: Backend{} }
	}
	selected := tx.select()!
	assert selected[0][0] == Value(42)
	assert selected[0][1] == Value('row')
}

fn rows() bool { return false }

interface Base[T] {
mut:
	rows() ![][]T
}

interface Child[T] {
	Base
}

interface Leaf[T] {
	Child
}

struct GenericBackend {}

fn (mut backend GenericBackend) rows() ![][]int {
	return [[42, 43]]
}

struct Holder {
mut:
	conn Leaf[int]
}

fn (mut holder Holder) forward() ![][]int {
	return holder.conn.rows()
}

fn check_inherited_generic_interface_return() ! {
	mut holder := Holder{ conn: GenericBackend{} }
	values := holder.forward()!
	assert values == [[42, 43]]
	assert !rows()
}

fn test_inherited_interface_result_returns_ignore_free_function_collisions() ! {
	check_inherited_interface_return()!
	check_inherited_generic_interface_return()!
}
