// Copyright (c) 2019-2024 Felipe Pena. All rights reserved.
// Use of this source code is governed by an MIT license that can be found in the LICENSE file.
@[has_globals]
module debug

// function call location trace
@[markused]
pub struct FnTrace {
pub:
	name string
	file string
	line i64
}

@[markused]
__global g_callstack = []FnTrace{}

@[markused]
struct CallstackCheckpoint {
	depth    int
	replaced bool
	previous FnTrace
}

@[markused]
fn callstack_push(name string, file string, line i64, replace bool) CallstackCheckpoint {
	// Other threads start with a zeroed TLS descriptor, before any V initializer.
	if g_callstack.cap == 0 {
		g_callstack = []FnTrace{cap: 8}
	}
	depth := g_callstack.len
	frame := FnTrace{ name: name, file: file, line: line }
	// A call inside another call's arguments is still in the same caller.
	if replace && depth > 0 {
		previous := g_callstack[depth - 1]
		g_callstack[depth - 1] = frame
		return CallstackCheckpoint{ depth: depth, replaced: true, previous: previous }
	}
	g_callstack << frame
	return CallstackCheckpoint{ depth: depth }
}

@[markused]
fn callstack_restore(checkpoint CallstackCheckpoint) {
	g_callstack.trim(checkpoint.depth)
	if checkpoint.replaced {
		g_callstack[checkpoint.depth - 1] = checkpoint.previous
	}
}

// dump_callstack dumps callstack to the user
@[markused]
pub fn dump_callstack() {
	bar := '-'.repeat(50).str
	C.printf(c'Backtrace:\n')
	C.printf(c'%s\n', bar)
	callstack_len := g_callstack.len
	for i := 0; i < callstack_len; i++ {
		item := g_callstack[i]
		C.printf(c'%s:%-4d | %s> %s\n', &char(item.file.str), item.line, ' '.repeat(i).str,
			item.name.str)
	}
	C.printf(c'%s\n', bar)
}

// callstack retrieves the supplied stack frame based on supplied depth
@[markused]
pub fn callstack(depth int) ?FnTrace {
	if depth >= g_callstack.len {
		return none
	}
	return g_callstack[depth]
}
