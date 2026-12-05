import os

fn test_inherited_interface_result_returns_ignore_free_function_collisions() {
	root := os.join_path(os.vtmp_dir(), 'inherited_interface_result_return_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, "module main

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
		inner: &Inner{conn: Backend{}}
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
interface Child[T] { Base }
interface Leaf[T] { Child }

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
    mut holder := Holder{conn: GenericBackend{}}
    values := holder.forward()!
    assert values == [[42, 43]]
    assert !rows()
}

fn main() {
	check_inherited_interface_return()!
	check_inherited_generic_interface_return()!
}
")!
	result := os.exec([@VEXE, '-no-retry-compilation', '-gc', 'none', 'run', source])
	assert result.exit_code == 0, result.output
}
