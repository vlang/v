// vtest build: amd64 || arm64
module context

import time

// UserContext stands in for a `Context` implemented outside this module, which is
// the only case that reaches the `else` branch of `Context.str`.
struct UserContext {
mut:
	ch chan int
}

fn (ctx UserContext) deadline() ?time.Time {
	return none
}

fn (ctx UserContext) value(_ Key) ?Any {
	return none
}

fn (mut ctx UserContext) done() chan int {
	return ctx.ch
}

fn (mut ctx UserContext) err() IError {
	return none
}

fn test_str_of_a_user_defined_context_names_its_concrete_type() {
	ctx := Context(UserContext{})
	assert ctx.str() == 'UserContext'
}

fn test_timer_context_str_shows_remaining_duration() {
	mut bg := background()
	future, cancel_future := with_timeout(mut bg, time.hour)
	defer { cancel_future() }
	expired, cancel_expired := with_timeout(mut bg, -time.hour)
	defer { cancel_expired() }
	assert !future.str().contains(' [-')
	assert expired.str().contains(' [-')
}

// a reasonable duration to block in an example
const short_duration = 1 * time.millisecond

// This example passes a context with an arbitrary deadline to tell a blocking
// function that it should abandon its work as soon as it gets to it.
fn test_with_deadline() {
	dur := time.now().add(short_duration)
	mut background := background()
	mut ctx, cancel := with_deadline(mut background, dur)

	defer {
		// Even though ctx will be expired, it is good practice to call its
		// cancellation function in any case. Failure to do so may keep the
		// context and its parent alive longer than necessary.
		cancel()
	}

	ctx_ch := ctx.done()
	select {
		_ := <-ctx_ch {
		}
		1 * time.second {
			panic('This should not happen')
		}
	}
}

// This example passes a context with a timeout to tell a blocking function that
// it should abandon its work after the timeout elapses.
fn test_with_timeout() {
	// Pass a context with a timeout to tell a blocking function that it
	// should abandon its work after the timeout elapses.
	mut background := background()
	mut ctx, cancel := with_timeout(mut background, short_duration)
	defer {
		cancel()
	}

	ctx_ch := ctx.done()
	select {
		_ := <-ctx_ch {
		}
		1 * time.second {
			panic('This should not happen')
		}
	}
}

fn test_background() {
	ctx := background()
	assert '&context.Background' == ctx.str()
	if _ := ctx.value('') {
		panic('This should never happen')
	}
}

fn test_todo() {
	ctx := todo()
	assert '&context.TODO' == ctx.str()
	if _ := ctx.value('') {
		panic('This should never happen')
	}
}

const not_found_value = &Value{
	val: 'key not found'
}

struct Value {
	val string
}

// This example demonstrates how a value can be passed to the context
// and also how to retrieve it if it exists.
fn test_with_value() {
	f := fn (ctx Context, key Key) &Value {
		if value := ctx.value(key) {
			match value {
				Value {
					return value
				}
				else {}
			}
		}
		return not_found_value
	}

	key := 'language'
	value := &Value{
		val: 'VAL'
	}
	ctx := with_value(background(), key, value)

	assert value == f(ctx, key)
	assert not_found_value == f(ctx, 'color')
}
