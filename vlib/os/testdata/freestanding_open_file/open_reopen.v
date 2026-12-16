module main

import os

// main is built with -freestanding and with -syscalls by open_file_freestanding_test.v. It
// opens, writes and reads back the file named by its argument, then reopens it, printing each
// outcome.
fn main() {
	path := os.args[1]
	mut f := os.open_file(path, 'w') or {
		println('open=err:${err.msg()}')
		exit(1)
	}
	println('open=ok')
	f.write_string('hello-fs') or { println('write=err:${err.msg()}') }
	f.close()
	content := os.read_file(path) or { 'err:${err.msg()}' }
	println('read=${content}')
	mut g := os.open_file(path, 'r') or {
		println('open2=err:${err.msg()}')
		exit(1)
	}
	g.reopen(path, 'r') or { println('reopen=err:${err.msg()}') }
	g.close()
}
