// vtest vflags: -ownership -autofree -gc none
@[has_globals]
module main

__global signer_drops int

interface Signer {
	name() string
}

struct EdSigner {}

fn (s EdSigner) name() string {
	return 'Ed'
}

struct Context {
	signer ?Signer
}

fn (ctx &Context) signer() !Signer {
	return ctx.signer or { error('missing signer') }
}

fn test_borrowed_optional_interface_accessor() {
	ctx := Context{ signer: EdSigner{} }
	for _ in 0 .. 3 {
		signer := ctx.signer() or { panic(err) }
		assert signer.name() == 'Ed'
	}
	empty := Context{}
	empty.signer() or {
		assert err.msg() == 'missing signer'
		return
	}
	assert false
}

interface Counter {
	values []int
	current() int
mut:
	increment()
}

struct SampleCounter {
mut:
	values []int
}

fn (counter SampleCounter) current() int {
	return counter.values[0]
}

fn (mut counter SampleCounter) increment() {
	counter.values[0]++
}

struct Holder {
	counter ?Counter
}

fn (h &Holder) get_counter() !Counter {
	return h.counter or { return error('missing counter') }
}

fn test_interface_clone_has_independent_fields_and_methods() {
	holder := Holder{ counter: SampleCounter{ values: [3] } }
	mut first := holder.get_counter() or { panic(err) }
	first.increment()
	assert first.current() == 4
	assert first.values[0] == 4
	second := holder.get_counter() or { panic(err) }
	assert second.current() == 3
	assert second.values[0] == 3
}

struct TrackedSigner {
	copy bool
}

fn (s TrackedSigner) name() string {
	return 'tracked'
}

fn (s TrackedSigner) clone() TrackedSigner {
	return TrackedSigner{ copy: true }
}

fn (mut s TrackedSigner) free() {
	if s.copy {
		// Count the temporary independently of the context's own signer.
		unsafe { signer_drops++ }
	}
}

fn test_autofree_drops_unwrapped_interface_after_dispatch() {
	ctx := Context{ signer: TrackedSigner{} }
	assert ctx.signer()!.name() == 'tracked'
	// The global counter is only written by the tracked signer's cleanup.
	assert unsafe { signer_drops } == 1
}
