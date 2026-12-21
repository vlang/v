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

fn (p Provider) enter_context() Guard {
	p.t.add('enter ${p.name}')
	return Guard{
		name: p.name
		t:    p.t
	}
}

fn (g &Guard) leave_context() {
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
	assert context.allocator.handle == unsafe { nil }
	with alloc {
		assert alloc.is_current()
		assert context.allocator.handle == alloc.context_allocator().handle
	}
	assert !alloc.is_current()
	assert context.allocator.handle == unsafe { nil }
}

fn helper_reads_context() u64 {
	return u64(context.allocator.handle)
}

fn test_context_is_forwarded_to_helpers() {
	assert helper_reads_context() == 0
	mut a := arena.new(arena.Config{})
	defer { a.free() }
	alloc := a.allocator()
	with alloc {
		assert helper_reads_context() == u64(alloc.context_allocator().handle)
	}
	assert helper_reads_context() == 0
}
