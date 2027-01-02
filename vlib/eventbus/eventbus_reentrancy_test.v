@[has_globals]
module main

import eventbus

struct ReentrantCtx {
mut:
	eb    &eventbus.EventBus[string]
	calls int
}

fn reentrant_handler(receiver voidptr, raw_ctx &ReentrantCtx, sender voidptr) {
	assert receiver == 0
	assert sender != 0
	mut ctx := unsafe { &ReentrantCtx(voidptr(raw_ctx)) }
	ctx.calls++
	// Mutate the registry from inside a handler: clear it and subscribe a
	// fresh once handler for the same event.
	if ctx.calls == 1 {
		ctx.eb.clear_all()
		ctx.eb.subscriber.subscribe_once('reentrant', reentrant_handler)
	}
}

fn test_publish_snapshot_survives_handler_mutation() {
	mut eb := eventbus.new[string]()
	mut ctx := &ReentrantCtx{ eb: eb }
	eb.subscriber.subscribe_once('reentrant', reentrant_handler)
	eb.publish('reentrant', eb, ctx)
	assert ctx.calls == 1
	// The once handler registered during publish must not be erased by the
	// cleanup for the handlers that were actually dispatched.
	assert eb.has_subscriber('reentrant')
	eb.publish('reentrant', eb, ctx)
	assert ctx.calls == 2
	assert !eb.has_subscriber('reentrant')
}
