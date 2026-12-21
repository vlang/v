import arena

@[heap]
struct Trace {
mut:
	log []string
}

fn (t &Trace) add(msg string) {
	unsafe { t.log << msg }
}

struct Provider {
	name string
	t    &Trace
}

struct Guard {
	name string
	t    &Trace
}

fn (p Provider) enter() Guard {
	p.t.add('enter ${p.name}')
	return Guard{
		name: p.name
		t:    p.t
	}
}

fn (g Guard) leave() {
	g.t.add('leave ${g.name}')
}

fn run_nested(t &Trace) {
	with Provider{
		name: 'outer'
		t:    t
	} {
		with Provider{
			name: 'inner'
			t:    t
		} {
			t.add('body')
		}
		t.add('between')
	}
}

fn test_nested_with_restores_in_reverse_order() {
	t := Trace{}
	run_nested(&t)
	assert t.log == ['enter outer', 'enter inner', 'body', 'leave inner', 'between', 'leave outer']
}

fn early_return(t &Trace) {
	with Provider{
		name: 'p'
		t:    t
	} {
		return
	}
}

fn test_with_restores_on_early_return() {
	t := Trace{}
	early_return(&t)
	assert t.log == ['enter p', 'leave p']
}

fn test_with_scopes_arena_allocator() {
	mut a := arena.new(arena.Config{})
	defer { a.free() }
	alloc := a.allocator()
	assert !alloc.is_current()
	with alloc {
		assert alloc.is_current()
	}
	assert !alloc.is_current()
}
