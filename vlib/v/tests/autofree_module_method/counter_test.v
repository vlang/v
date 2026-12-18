// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree
@[has_globals]
module counter

// A method in a module other than main frees the locals of a loop iteration,
// of a block, and of the function, the same as a function does.
__global freed_sum int

struct Test {
	a int
}

fn (t &Test) free() {
	unsafe {
		freed_sum += t.a
	}
}

fn make(a int) Test {
	return Test{a}
}

struct Maker {}

fn (m Maker) in_loop(n int) {
	for i in 1 .. n + 1 {
		t := make(i)
		_ = t
	}
}

fn (m Maker) in_block() {
	{
		t := make(10)
		_ = t
	}
}

fn (m Maker) at_end() {
	t := make(100)
	_ = t
}

fn test_method_frees_locals() {
	unsafe {
		freed_sum = 0
	}
	m := Maker{}
	m.in_loop(3)
	assert unsafe { freed_sum } == 6
	m.in_block()
	assert unsafe { freed_sum } == 16
	m.at_end()
	assert unsafe { freed_sum } == 116
}

// A method in a module other than main with a `!` call at the base of two
// selectors, followed by later `!` calls, frees only the locals declared so far.
struct Kind {
	kind int
}

struct Col {
	name string
	typ  Kind
}

struct Table {
	columns []Col
}

fn (t Table) column(name string) !Col {
	for c in t.columns {
		if c.name == name {
			return c
		}
	}
	return error('no column ${name}')
}

fn check(n int) ! {
	if n < 0 {
		return error('negative')
	}
}

fn (t Table) create(names []string, n int) !string {
	mut count := 0
	for name in names {
		if t.column(name)!.typ.kind == 1 {
			count++
		}
	}
	check(n)!
	label := 'index${count}'
	check(n - 1)!
	return '${label}'
}

fn test_method_propagation_under_selectors() {
	t := Table{[Col{'a', Kind{1}}, Col{'b', Kind{2}}]}
	assert t.create(['a', 'b'], 1)! == 'index1'
	assert (t.create(['a', 'b'], -1) or { err.msg() }) == 'negative'
	assert (t.create(['a', 'b'], 0) or { err.msg() }) == 'negative'
	assert (t.create(['c'], 1) or { err.msg() }) == 'no column c'
}
