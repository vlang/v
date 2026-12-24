import arena
import context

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
	with
	Provider{
		name: 'outer'
		t:    t
	}
	{
		with
		Provider{
			name: 'inner'
			t:    t
		}
		{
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
	with
	Provider{
		name: 'p'
		t:    t
	}
	{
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
	with
	alloc
	{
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
	with
	alloc
	{
		assert helper_reads_context() == u64(alloc.context_allocator().handle)
	}
	assert helper_reads_context() == 0
}

fn value_reads_context() u64 {
	return u64(context.allocator.handle)
}

// Binding rule 4: a function value uses the invocation context, not the
// context where it was obtained.
fn test_function_value_uses_invocation_context() {
	mut a := arena.new(arena.Config{})
	defer { a.free() }
	f := value_reads_context
	assert f() == 0
	with
	a.allocator()
	{
		assert f() != 0
	}
	assert f() == 0
}

// Binding rule 6: a deferred function registered inside a `with` block
// observes the block's override while it runs, before the restore.
fn test_defer_inside_with_observes_override() {
	mut a := arena.new(arena.Config{})
	defer { a.free() }
	mut seen := u64(0)
	with
	a.allocator()
	{
		defer { seen = u64(context.allocator.handle) }
	}
	assert seen != 0
	assert context.allocator.handle == unsafe { nil }
}

fn spawned_read() u64 {
	return u64(context.allocator.handle)
}

// Binding rule 5: spawn copies the parent context at spawn time, so a later
// override does not reach a thread that was already started.
fn test_spawn_copies_context_at_spawn_time() {
	mut a := arena.new(arena.Config{})
	defer { a.free() }
	outside := spawn spawned_read()
	outside_value := outside.wait()
	assert outside_value == 0
	with
	a.allocator()
	{
		inside := spawn spawned_read()
		inside_value := inside.wait()
		assert inside_value == u64(a.allocator().context_allocator().handle)
	}
}
