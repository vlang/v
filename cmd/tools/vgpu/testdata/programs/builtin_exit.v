module main

#include <stdio.h>

fn C.fputs(s &char, stream voidptr) i32
fn C.signal(sig i32, handler voidptr) voidptr
fn C.raise(sig i32) i32

const words = ['x', 'y']
const total = count()

fn count() int {
	return words.len
}

fn bye() {
	println('bye ${total} ${words[1]}')
}

fn first() {
	println('first registered runs last')
}

struct Node {
mut:
	next &Node = unsafe { nil }
	data voidptr
}

struct Plain {
	n int
}

fn (e Plain) msg() string {
	return 'plain'
}

fn (e Plain) code() int {
	return e.n
}

struct MyErr {
	Error
	n int
}

fn (e MyErr) msg() string {
	return 'my ${e.n}'
}

fn make(n int) IError {
	return IError(MyErr{
		n: n
	})
}

fn check(n int) bool {
	if _unlikely_(n < 3 || n > 100) {
		return true
	}
	return _likely_(n == 5) && !_unlikely_(n == 6)
}

fn main() {
	at_exit(first) or {}
	at_exit(bye) or { panic(err) }
	C.fputs(c'to stdout\n', C.stdout)
	C.fputs(c'', C.stderr)
	println(unsafe { voidptr(C.environ) } == unsafe { nil })
	println(check(2))
	println(check(5))
	println(check(6))
	println(make(3).msg())
	e := make(4)
	println(IError(e).msg())
	p := IError(Plain{
		n: 8
	})
	println('${p.msg()} ${p.code()}')
	mut node := Node{}
	println(node.next == nil)
	node.data = nil
	println(nil != node.data)
	println(isnil(nil))
	println(C.EOF)
	println(C.WNOHANG)
	mut a := [u8(1), 2, 3, 4]
	println(copy(mut a, [u8(9), 8]))
	println('${a[0]} ${a[1]} ${a[2]}')
	flush_stdout()
}
